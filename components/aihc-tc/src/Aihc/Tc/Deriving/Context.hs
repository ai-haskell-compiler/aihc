{-# LANGUAGE OverloadedStrings #-}

-- | Infer the contexts of the deriving plans of a module batch.
--
-- An anyclass context comes from the instantiated superclasses and default
-- signatures of the class. A stock context asks the class of every
-- constructor field, and the contexts that coerce another instance ask the
-- class of the type they coerce from: the representation for a newtype and
-- the via type for a via. The whole batch is visible while simplifying those
-- predicates, so recursive and mutually recursive derived instances are
-- independent of source order. Type family applications in a predicate are
-- reduced with the equations registered so far before an instance head is
-- matched, so a default signature that constrains @Rep a@ resolves once the
-- derived @Generic@ instance of the batch is registered.
module Aihc.Tc.Deriving.Context
  ( inferDerivingContexts,
    isContextFreeStockPlan,
    settleContextFreePlans,
    derivingObligations,
    UnliftedFieldType,
    unliftedFieldReferences,
    newtypeRepresentation,
    stockFieldTypes,
    GenericField (..),
    generic1FieldShapes,
    functorClassTyCon,
    functorialFieldUses,
    typeTyVars,
    declDerivingPlans,
    moduleDerivingPlans,
    replaceModulePlans,
    planKey,
  )
where

import Aihc.Resolve (PackageId)
import Aihc.Tc.Annotations
  ( TcDerivingContext (..),
    TcDerivingPlan (..),
    TcDerivingStrategy (..),
    TcDictBinderAnnotation (..),
    renderTcType,
  )
import Aihc.Tc.Constraint (CtOrigin (..), mkWantedCt)
import Aihc.Tc.Deriving.Functorial (FieldUse, FunctionFields, fieldUse, fieldUseObligations, splitLastArgument)
import Aihc.Tc.Deriving.References (DerivingReferences (..), StockClassLocation (..), UnliftedFieldReferences (..), referenceIdentity)
import Aihc.Tc.Deriving.StockClass (StockMethods (..), StockObligations (..), generatesStockMethods, stockClassMethodsOf, stockClassObligationsOf)
import Aihc.Tc.Env (AssociatedTypeInfo (..), ClassInfo (..), DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..), InstanceEnv, InstanceInfo (..), TyConFlavor (..), TypeFamilyInstanceInfo (..), instanceEnvForClassArguments)
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), solveConstraints)
import Aihc.Tc.Solve.Dict (matchInstanceKinds, reductionOverflowError, typeLitClassSort)
import Aihc.Tc.Solve.Family (reclassifyIrreduciblePred, reducePredFamilies)
import Aihc.Tc.Solve.FunDep (improveFunDeps)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Solve.NormalForm (reductionDepthLimit)
import Aihc.Tc.Syntax
  ( DataDecl (..),
    DataFamilyInst (..),
    Decl (..),
    DerivingClause (..),
    Module (..),
    NewtypeDecl (..),
    StandaloneDerivingDecl (..),
  )
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring)
import Aihc.Tc.Zonk (zonkType)
import Control.Applicative ((<|>))
import Control.Monad (foldM, mfilter, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, gets, modify')
import Data.Bifunctor (first)
import Data.Either (isRight, lefts, rights)
import Data.List (find, nub, nubBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe, maybeToList)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Infer every attached context in the batch and record it in the plan.
-- A plan whose obligations cannot be met reports an unsolved constraint and
-- keeps its unresolved context, so no instance is generated for it.
inferDerivingContexts :: [Module] -> TcM [Module]
inferDerivingContexts modules = do
  kinds <- getKinds
  unlifted <- unliftedFieldReferences
  existingInstances <- getInstanceEnv
  let originalPlans = concatMap moduleDerivingPlans modules
  trialForwarded <- concat <$> mapM forwardedFamilyEquations originalPlans
  trialEnvironment <- derivingEnv kinds unlifted existingInstances trialForwarded originalPlans
  let selectPlan plan
        -- GHC uses stock deriving when the representation type does not
        -- eta-reduce to the instance head. This applies also to a
        -- standalone instance with an explicit context, such as
        -- @deriving instance Functor M@ for @newtype M a = M (Name -> Maybe a)@.
        | tcDerivingStockFallback plan,
          Left _ <- newtypeRepresentation plan =
            plan {tcDerivingStrategy = TcDerivingStock}
        | tcDerivingStockFallback plan,
          TcDerivingInferContext <- tcDerivingContext plan,
          Left _ <- inferredContext trialEnvironment plan =
            plan {tcDerivingStrategy = TcDerivingStock}
        | otherwise = plan
      selectedPlans = map selectPlan originalPlans
  forwarded <- concat <$> mapM forwardedFamilyEquations selectedPlans
  environment <- derivingEnv kinds unlifted existingInstances forwarded selectedPlans
  contextPlans <- mapM (inferPlanContext kinds unlifted environment) selectedPlans
  pure (map (replaceModulePlans contextPlans) modules)

-- | The identity of one unlifted type whose fields a derived @Eq@ or @Ord@
-- compares with primitive operators: its package, module, and name.
type UnliftedFieldType = (PackageId, Text, Text)

-- | Each unlifted field type of the reference table with its operators.
unliftedFieldReferences :: TcM [(UnliftedFieldType, UnliftedFieldReferences)]
unliftedFieldReferences = do
  references <- getDerivingReferences
  primPackage <- getPrimPackage
  pure
    [ (referenceIdentity primPackage primPackage (unliftedFieldType field), field)
    | field <- derivingUnliftedFields references
    ]

-- | Whether a field type is one of the unlifted types.
isUnliftedFieldType :: [UnliftedFieldType] -> TcType -> Bool
isUnliftedFieldType unlifted ty =
  case ty of
    TcTyCon tyCon [] -> (tyConPackageId tyCon, tyConModuleName tyCon, tyConName tyCon) `elem` unlifted
    _ -> False

-- | Whether a plan generates a stock instance that needs no context and
-- registers declarations of its own that the other contexts of the batch
-- depend on. A derived @Generic@ or @Generic1@ instance declares the
-- representation family equation of its datatype; a default signature of
-- another class in the same clause constrains that representation, so the
-- instance has to be registered before that context is inferred.
isContextFreeStockPlan :: TcDerivingPlan -> Bool
isContextFreeStockPlan plan =
  tcDerivingStrategy plan == TcDerivingStock
    && stockClassObligationsOf (tcDerivingClassName plan) == Just NoObligations

-- | Give every context-free stock plan of a module its context, so that it
-- can be generated ahead of context inference. The context is empty,
-- except for a @Generic1@ plan, which needs @Functor@ of a type variable
-- at the outer type of each composed field. It is @Functor m@ for the
-- field @m (Maybe a)@ of @MaybeT m a@, as in GHC. The argument is the
-- @Functor@ class.
--
-- A composition whose outer type is headed by a type constructor adds
-- nothing. The check of the generated body finds its instance. Thus no
-- other plan of the batch can change this context.
settleContextFreePlans :: Maybe TyCon -> Module -> Module
settleContextFreePlans functorClass modu = replaceModulePlans (map settle (moduleDerivingPlans modu)) modu
  where
    settle plan
      | isContextFreeStockPlan plan,
        TcDerivingInferContext <- tcDerivingContext plan =
          plan {tcDerivingContext = TcDerivingExplicitContext (settledContext plan)}
      | otherwise = plan
    settledContext plan =
      case (stockClassMethodsOf (tcDerivingClassName plan), functorClass, generic1FieldShapes plan) of
        (Just StockGeneric1Methods, Just functor, Right shapes) ->
          nub [ClassPred functor [outer] | outer <- concatMap composedOuterTypes (concat shapes), headedByTyVar outer]
        _ -> []
    composedOuterTypes field =
      case field of
        GenericComposed outer inner -> outer : composedOuterTypes inner
        _ -> []
    headedByTyVar ty =
      case ty of
        TcTyVar _ -> True
        TcAppTy function _ -> headedByTyVar function
        _ -> False

-- | The @Functor@ class, as the stock class table locates it.
functorClassTyCon :: TcM (Maybe TyCon)
functorClassTyCon = do
  references <- getDerivingReferences
  pure $ case [location | location <- derivingStockClasses references, stockLocationName location == "Functor"] of
    StockClassLocation (Just package) moduleName name : _ -> Just (mkTyConWithOrigin package moduleName name 1)
    _ -> Nothing

-- | What a field of a generic representation does with the last parameter
-- of the datatype. A @Generic@ representation only has 'GenericConstant'
-- fields.
data GenericField
  = -- | The field does not use the parameter. It is a @Rec0@.
    GenericConstant !TcType
  | -- | The field is the parameter. It is a @Par1@.
    GenericParameter
  | -- | The field is a type applied to the parameter, as @f a@. It is a
    -- @Rec1 f@.
    GenericApplied !TcType
  | -- | The field is a type applied to another use of the parameter, as
    -- @f (g a)@. It is a composition @f :.: Rep1 (g a)@, and @fmap@ of
    -- @f@ converts the inner values.
    GenericComposed !TcType !GenericField
  deriving (Eq, Show)

-- | The fields of every constructor of a @Generic1@ plan.
--
-- As in GHC, a field can use the parameter only as the last argument of a
-- type, or of a type in such a position. A field that uses it in another
-- position, as in @a -> Int@ or @Either a Int@, has no representation.
generic1FieldShapes :: TcDerivingPlan -> Either String [[GenericField]]
generic1FieldShapes plan = do
  (parameter, fieldTypes) <- stockFunctorialFields plan
  mapM (mapM (generic1Field parameter)) fieldTypes
  where
    generic1Field parameter ty
      | not (typeMentionsTyVar parameter ty) = Right (GenericConstant ty)
      | TcTyVar tyVar <- ty, tvUnique tyVar == tvUnique parameter = Right GenericParameter
      | otherwise = generic1Container parameter ty
    generic1Container parameter ty =
      case splitLastArgument ty of
        Just (function, argument)
          | not (typeMentionsTyVar parameter function) ->
              case argument of
                TcTyVar tyVar | tvUnique tyVar == tvUnique parameter -> Right (GenericApplied function)
                _ -> GenericComposed function <$> generic1Container parameter argument
        _ ->
          Left
            ( "stock Generic1 deriving cannot use the parameter "
                <> T.unpack (tvName parameter)
                <> " in the field type "
                <> renderTcType ty
                <> "; the parameter must be the last argument of a type"
            )

-- | Everything context simplification needs about the batch: the instances
-- and deriving plans in scope, indexed by class source name, and the context
-- inferred for each plan whose context is left to the compiler.
--
-- Instance and plan lists keep their original order, because simplification
-- commits to the first alternative that succeeds.
data DerivingEnv = DerivingEnv
  { -- | The instances in scope before the batch. The environment of the
    -- type checker state groups them by class already. A second group
    -- step for each batch was 3% of a --no-code install.
    derivingEnvInstances :: !InstanceEnv,
    derivingEnvPlans :: !(MonoidMap GlobalName [TcDerivingPlan]),
    derivingEnvContexts :: !(Map PlanKey (Either Obstacle [Pred])),
    -- | The associated type equations that the newtype and via plans of the
    -- batch will declare. The plans register them only after context
    -- inference, but a superclass obligation can need them, as
    -- @Additive (Mag (Wrapped a))@ needs @Mag (Wrapped a) = Mag a@.
    derivingEnvForwarded :: ![(TcType, TcType)],
    -- | The contexts to use after the search goes through an instance
    -- declaration of the environment. The dictionary function of that
    -- instance builds a new dictionary, so a reused plan that the search
    -- finds below it does not stand on itself. 'Nothing' keeps the
    -- contexts as they are.
    derivingEnvGuardedContexts :: !(Maybe (Map PlanKey (Either Obstacle [Pred]))),
    -- | The predicates that the search simplifies now through an instance
    -- that builds a new dictionary. When the search finds one of them
    -- again, the predicate holds by the cycle, as in the solver of GHC.
    -- @Show (Fix P)@ needs @Show (P (Fix P))@ through @instance Show (f
    -- (Fix f)) => Show (Fix f)@, and that needs @Show (Fix P)@ again.
    derivingEnvVisiting :: !(Set (Exact Pred)),
    -- | The number of instances that the search is in now. An instance such
    -- as @instance Eq (W [a]) => Eq (W a)@ needs a larger predicate at each
    -- step, so no predicate comes back and 'derivingEnvVisiting' does not
    -- stop the search. The 'reductionDepthLimit' stops it.
    derivingEnvDepth :: !Int,
    -- | The variables that the enclosing quantified obligations bind.
    derivingEnvBound :: !(Set Unique)
  }

-- | Why a predicate has no context.
data Obstacle
  = -- | No instance gives the predicate, and it cannot be in the context.
    NoInstance !Pred
  | -- | The search for the predicate reached the 'reductionDepthLimit'.
    TooDeep !Pred
  deriving (Eq)

-- | The search for the contexts of one plan. It keeps what it found, so that
-- it searches a predicate one time. An instance can need one predicate at
-- two places, as @instance (Eq (F a), Eq (G a)) => Eq (T a)@ does when the
-- instances of @F@ and @G@ both need @Eq (T [a])@. If the search did not
-- keep the results, each level would double the work.
type Search = StateT Searched TcM

-- | What the search found.
data Searched = Searched
  { -- | The results that hold at each place.
    searchedResults :: !(Map SearchKey (Either Obstacle [Pred])),
    -- | The successes that stand on a predicate of 'derivingEnvVisiting'.
    -- An entry says: below the instance of that predicate, this context is
    -- sufficient. When the search of that predicate ends with a success, its
    -- context goes into the entry. When it ends with a failure, the entry
    -- has no use outside a new search of that predicate.
    searchedInCycle :: !(Map SearchKey Simplified)
  }

-- | The parts of the place that the result for a predicate depends on:
-- whether the contexts are the guarded ones, and the variables of the
-- predicate that a quantified obligation binds.
type SearchKey = (Bool, Set Unique, Exact Pred)

-- | The context that a predicate needs, and the predicates of
-- 'derivingEnvVisiting' that it stands on.
data Simplified = Simplified
  { simplifiedContext :: ![Pred],
    simplifiedCycles :: !(Set (Exact Pred))
  }

instance Semigroup Simplified where
  Simplified context cycles <> Simplified context' cycles' = Simplified (context <> context') (cycles <> cycles')

instance Monoid Simplified where
  mempty = Simplified [] Set.empty

-- | The success of a predicate that needs only the given context.
needsContext :: [Pred] -> Simplified
needsContext context = Simplified context Set.empty

-- | The result that the search has for a predicate. A success that stands
-- on other predicates holds only below their instances, which are the given
-- set.
lookupSearched :: Set (Exact Pred) -> SearchKey -> Search (Maybe (Either Obstacle Simplified))
lookupSearched visiting key =
  gets $ \searched ->
    (fmap needsContext <$> Map.lookup key (searchedResults searched))
      <|> (Right <$> mfilter ((`Set.isSubsetOf` visiting) . simplifiedCycles) (Map.lookup key (searchedInCycle searched)))

-- | Record a success. Each entry that stands on the predicate takes its
-- context, and then stands on the predicates that the success stands on.
recordSimplified :: SearchKey -> Simplified -> Search Simplified
recordSimplified key@(_, _, predicate) found = do
  let result = closeCycle predicate found
  modify' $ \searched ->
    let inCycle = Map.insert key result (Map.map close (searchedInCycle searched))
        close entry
          | predicate `Set.member` simplifiedCycles entry = closeCycle predicate (entry <> result)
          | otherwise = entry
        (closed, open) = Map.partition (Set.null . simplifiedCycles) inCycle
     in Searched (Map.map (Right . simplifiedContext) closed `Map.union` searchedResults searched) open
  pure result

-- | The success after the search of the predicate ended: the cycles that go
-- through the predicate are closed.
closeCycle :: Exact Pred -> Simplified -> Simplified
closeCycle predicate (Simplified context cycles) = Simplified (nubBy equalPred context) (Set.delete predicate cycles)

-- | Record a failure. No assumption about 'derivingEnvVisiting' can make a
-- search fail, so the failure holds at each place.
recordObstacle :: SearchKey -> Obstacle -> Search ()
recordObstacle key obstacle =
  modify' (\searched -> searched {searchedResults = Map.insert key (Left obstacle) (searchedResults searched)})

derivingEnv :: TcKinds -> [(UnliftedFieldType, UnliftedFieldReferences)] -> InstanceEnv -> [(TcType, TcType)] -> [TcDerivingPlan] -> TcM DerivingEnv
derivingEnv kinds unlifted existingInstances forwarded plans = do
  contexts <- solveContexts Map.empty
  pure base {derivingEnvContexts = contexts}
  where
    base =
      DerivingEnv
        { derivingEnvInstances = existingInstances,
          derivingEnvPlans = groupByClass (tyConKey . tcDerivingClassTyCon) plans,
          derivingEnvContexts = Map.empty,
          derivingEnvForwarded = forwarded,
          derivingEnvGuardedContexts = Nothing,
          derivingEnvVisiting = Set.empty,
          derivingEnvDepth = 0,
          derivingEnvBound = Set.empty
        }
    -- The values of a class keep their order. The walk starts at the last
    -- value and puts each value in front of its group, so each step is
    -- constant. An append to the end of a group would make the group
    -- quadratic in its size.
    groupByClass classKey values = MonoidMap.fromListWith (flip (<>)) [(classKey value, [value]) | value <- reverse values]

    inferable = [(plan, obligations) | plan <- plans, Just (Right obligations) <- [inferableObligations kinds unlifted plan]]
    reusing = [plan | (plan, _) <- inferable, reusesInstance (tcDerivingStrategy plan)]

    -- A structural instance can be recursive, so every plan starts from an
    -- empty context and the iteration only removes what the batch cannot
    -- give. A plan that reuses an instance must not stand on itself through
    -- reused instances only. The second iteration finds these plans: each
    -- reusing plan starts blocked and the structural contexts stay fixed,
    -- so a structural instance breaks a cycle and a reused one does not.
    -- An instance declaration also breaks a cycle, because its dictionary
    -- function builds a new dictionary. Below such an instance, the search
    -- uses the structural contexts. Thus @newtype S = S (Int, [S])
    -- deriving newtype C@ stands on @C S@ through @C [a]@, as in GHC.
    -- A rejected plan keeps its blocked context, which can block other
    -- plans, so the search starts again until no new plan is rejected.
    solveContexts :: Map PlanKey (Either Obstacle [Pred]) -> TcM (Map PlanKey (Either Obstacle [Pred]))
    solveContexts rejected = do
      let isOpen plan = not (Map.member (planKey plan) rejected)
      structural <-
        iterateContexts Nothing isOpen (length inferable + 2) $
          rejected `Map.union` Map.fromList [(planKey plan, Right []) | (plan, _) <- inferable]
      grounded <-
        iterateContexts (Just structural) (\plan -> isOpen plan && reusesInstance (tcDerivingStrategy plan)) (length reusing + 2) $
          Map.fromList [(planKey plan, Left (NoInstance (planPredicate plan))) | plan <- reusing, isOpen plan] `Map.union` structural
      let newlyRejected =
            Map.fromList
              [ (planKey plan, Left blocked)
              | plan <- reusing,
                isOpen plan,
                Just (Left blocked) <- [Map.lookup (planKey plan) grounded]
              ]
      if Map.null newlyRejected
        then pure structural
        else solveContexts (rejected `Map.union` newlyRejected)

    -- Contexts are inferred simultaneously, so a plan can refer to a plan
    -- declared later, or to itself through a cycle, without the search
    -- re-deriving the same plan once per path through the batch. Only the
    -- selected plans change. The other contexts stay as they are.
    iterateContexts :: Maybe (Map PlanKey (Either Obstacle [Pred])) -> (TcDerivingPlan -> Bool) -> Int -> Map PlanKey (Either Obstacle [Pred]) -> TcM (Map PlanKey (Either Obstacle [Pred]))
    iterateContexts guarded selected fuel contexts
      | fuel <= 0 = pure contexts
      | otherwise = do
          let environment = base {derivingEnvContexts = contexts, derivingEnvGuardedContexts = guarded}
          updates <-
            mapM
              (\(plan, obligations) -> (,) (planKey plan) . fmap (nubBy equalPred) <$> simplifyObligations kinds environment plan obligations)
              [entry | entry@(plan, _) <- inferable, selected plan]
          let next = Map.fromList updates `Map.union` contexts
          if next == contexts then pure contexts else iterateContexts guarded selected (fuel - 1) next

-- | The obligations of a plan whose context the compiler has to infer, or
-- 'Nothing' when the plan carries its context or needs no inference. A
-- 'Left' reports why the plan cannot be derived.
inferableObligations :: TcKinds -> [(UnliftedFieldType, UnliftedFieldReferences)] -> TcDerivingPlan -> Maybe (Either String [Pred])
inferableObligations kinds unlifted plan =
  case tcDerivingContext plan of
    TcDerivingInferContext -> derivingObligations kinds unlifted plan
    TcDerivingExplicitContext {} -> Nothing

-- | The predicates that the generated instance body of a plan needs, before
-- simplification, or 'Nothing' for a strategy that generates nothing.
derivingObligations :: TcKinds -> [(UnliftedFieldType, UnliftedFieldReferences)] -> TcDerivingPlan -> Maybe (Either String [Pred])
derivingObligations kinds unlifted plan =
  case tcDerivingStrategy plan of
    TcDerivingAnyclass -> Just (Right (anyClassObligations kinds plan))
    TcDerivingStock
      | generatesStockMethods (tcDerivingClassName plan),
        Just shape <- stockClassObligationsOf (tcDerivingClassName plan) ->
          Just $ case shape of
            FieldObligations -> fieldObligations
            DataObligations -> ((superclassObligations kinds plan <> argumentObligations) <>) <$> fieldObligations
            -- The superclasses come first, as GHC does. A derived Traversable
            -- must satisfy the context of a hand-written Functor instance,
            -- such as @Monad m => Functor (ListT m)@.
            FunctorialObligations functions -> (superclassObligations kinds plan <>) <$> functorialObligations kinds functions plan
            NoObligations -> Right []
      | otherwise -> Nothing
    TcDerivingNewtype ->
      Just (coercedObligations kinds plan <$> newtypeRepresentation plan)
    TcDerivingVia viaType -> Just (Right (coercedObligations kinds plan viaType))
  where
    argumentObligations =
      case reverse (tcDerivingHeadTypes plan) of
        TcTyCon _ arguments : _
          | all hasLiftedTypeKind arguments -> map (ClassPred (tcDerivingClassTyCon plan) . (: [])) arguments
        _ -> []
    hasLiftedTypeKind argument =
      case argument of
        TcTyVar tyVar | KType <- tvKind tyVar -> True
        _ -> False
    fieldObligations = map (ClassPred (tcDerivingClassTyCon plan) . (: [])) . concatMap (filter (not . handledPrimitively)) <$> stockFieldTypes plan
    handledPrimitively ty = comparedPrimitively ty || shownPrimitively ty
    -- A derived Eq or Ord compares an unlifted field with the primitive
    -- operators of its type, so the field asks nothing of the context.
    comparedPrimitively ty =
      stockClassMethodsOf (tcDerivingClassName plan) `elem` [Just StockEqMethods, Just StockOrdMethods]
        && isUnliftedFieldType (map fst unlifted) ty
    -- A derived Show boxes an Int#, Word#, Char#, Float#, or Double# field
    -- and appends its primitive suffix.
    shownPrimitively ty =
      stockClassMethodsOf (tcDerivingClassName plan) == Just StockShowMethods
        && isUnliftedFieldType [identity | (identity, UnliftedFieldReferences {unliftedFieldShow = Just _}) <- unlifted] ty

-- | Whether a strategy reuses the instance of another type instead of
-- generating a structural one. A structural instance can be recursive, so a
-- context that refers to the plan itself is admissible there. A reused one
-- would stand on itself, unless a structural instance is in the cycle. Anyclass deriving generates a structural instance:
-- a generic default walks the representation of the datatype, so the
-- obligation of a recursive field is the instance being derived, exactly as
-- for a stock one.
reusesInstance :: TcDerivingStrategy -> Bool
reusesInstance strategy =
  case strategy of
    TcDerivingAnyclass -> False
    TcDerivingNewtype -> True
    TcDerivingVia {} -> True
    TcDerivingStock -> False

-- | The obligations of a plan that coerces the methods of another type's
-- instance: the superclasses at the derived head, which the generated
-- dictionary carries itself, and the class at the type the methods come
-- from. Newtype deriving coerces from the representation, deriving via from
-- the via type.
coercedObligations :: TcKinds -> TcDerivingPlan -> TcType -> [Pred]
coercedObligations kinds plan source = superclassObligations kinds plan <> methods
  where
    methods = [ClassPred (tcDerivingClassTyCon plan) (init (tcDerivingHeadTypes plan) <> [source]) | not (null (tcDerivingClassMethods plan))]

-- | The superclasses of the class at the derived head.
superclassObligations :: TcKinds -> TcDerivingPlan -> [Pred]
superclassObligations kinds plan =
  mapMaybe (constraintTypeToPred kinds . applySubst substitution . tcDictBinderType) (tcDerivingClassSuperClasses plan)
  where
    substitution = Map.fromList (zip (map tvUnique (tcDerivingClassTyVars plan)) (tcDerivingHeadTypes plan))

inferPlanContext :: TcKinds -> [(UnliftedFieldType, UnliftedFieldReferences)] -> DerivingEnv -> TcDerivingPlan -> TcM TcDerivingPlan
inferPlanContext kinds unlifted environment plan =
  case inferableObligations kinds unlifted plan of
    Nothing -> pure plan
    Just (Left message) -> do
      emitError (tcDerivingSourceSpan plan) (OtherError message)
      pure plan
    Just (Right _) ->
      case inferredContext environment plan of
        Left obstacle -> do
          emitError (tcDerivingSourceSpan plan) $
            case obstacle of
              NoInstance predicate -> UnsolvedWanted predicate (InstOrigin (tcDerivingClassName plan))
              TooDeep predicate -> reductionOverflowError predicate
          pure plan
        Right context ->
          pure plan {tcDerivingContext = TcDerivingExplicitContext context}

inferredContext :: DerivingEnv -> TcDerivingPlan -> Either Obstacle [Pred]
inferredContext environment plan =
  Map.findWithDefault (Left (NoInstance (planPredicate plan))) (planKey plan) (derivingEnvContexts environment)

-- | The associated type equations that a plan declares. For a newtype or
-- via plan, each equation sends the family at the derived head to the
-- family at the type that the methods come from, as the generated instance
-- does. For an anyclass plan, each equation is the default equation of the
-- class at the derived head. A default signature can constrain the family,
-- as @Unwrapped s ~ GUnwrapped (Rep s)@ in the @Wrapped@ class of lens.
forwardedFamilyEquations :: TcDerivingPlan -> TcM [(TcType, TcType)]
forwardedFamilyEquations plan =
  case source of
    Nothing
      | tcDerivingStrategy plan == TcDerivingAnyclass -> do
          info <- lookupClass (tcDerivingClassTyCon plan)
          let heads = tcDerivingHeadTypes plan
              instantiate defaultArgument position =
                case position of
                  Just index | index < length heads -> heads !! index
                  _ -> defaultArgument
          pure
            [ (left, applySubst substitution (tfiiRight equation))
            | Just classInfo <- [info],
              associated <- ciAssociatedTypes classInfo,
              Just equation <- [atiDefault associated],
              TcTyConApp family kindArguments defaultArguments <- [tfiiLeft equation],
              let left = TcTyConApp family kindArguments (zipWith instantiate defaultArguments (atiClassParams associated <> repeat Nothing)),
              Just substitution <- [matchTypes [tfiiLeft equation] [left]]
            ]
    Nothing -> pure []
    Just sourceType -> do
      info <- lookupClass (tcDerivingClassTyCon plan)
      let heads = tcDerivingHeadTypes plan
          sourceHeads = init heads <> [sourceType]
      pure
        [ (TcTyCon (atiTyCon associated) (map (heads !!) positions), TcTyCon (atiTyCon associated) (map (sourceHeads !!) positions))
        | Just classInfo <- [info],
          associated <- ciAssociatedTypes classInfo,
          Just positions <- [sequence (atiClassParams associated)],
          all (< length heads) positions
        ]
  where
    source =
      case tcDerivingStrategy plan of
        TcDerivingNewtype -> either (const Nothing) Just (newtypeRepresentation plan)
        TcDerivingVia viaType -> Just viaType
        _ -> Nothing

-- | Rewrite each family application of a predicate that an equation of the
-- batch matches.
forwardPredFamilies :: [(TcType, TcType)] -> Pred -> Pred
forwardPredFamilies [] predicate = predicate
forwardPredFamilies equations predicate =
  case predicate of
    ClassPredApp classTyCon classKindArguments arguments -> ClassPredApp classTyCon (map forward classKindArguments) (map forward arguments)
    EqPred left right -> EqPred (forward left) (forward right)
    IParamPred name payload -> IParamPred name (forward payload)
    IrredPred constraint -> IrredPred (forward constraint)
    QuantifiedPred variables antecedents consequent ->
      QuantifiedPred variables (map (forwardPredFamilies equations) antecedents) (forwardPredFamilies equations consequent)
  where
    forward ty =
      case ty of
        TcKindedTyCon {} -> ty
        TcTyConApp tyCon kindArguments arguments ->
          let ty' = TcTyConApp tyCon kindArguments (map forward arguments)
           in case [applySubst substitution right | (left, right) <- equations, Just substitution <- [matchTypes [left] [ty']]] of
                rewritten : _ -> rewritten
                [] -> ty'
        TcFunTy argument result -> TcFunTy (forward argument) (forward result)
        TcAppTy function argument -> TcAppTy (forward function) (forward argument)
        _ -> ty

-- | Simplify the obligations of a plan to its context.
--
-- An obligation without a type variable cannot add a predicate to the
-- context. The simplifier matches instance heads only and does not improve
-- through functional dependencies. Thus it cannot solve all of these
-- obligations. The aeson instances for a generic sum need the dependency of
-- @AllNullary f allNullary | f -> allNullary@, for example. When the
-- simplifier cannot solve such an obligation, the full solver tries it. If
-- the full solver solves it, the obligation adds nothing to the context.
--
-- The full solver does not have the instances of the batch yet. Thus the
-- check gives it each other plan whose context is known, as an instance
-- with that context. A record of deriving-aeson needs this: its obligation
-- needs a functional dependency, and a field can need an instance that the
-- same module derives. A plan that is still blocked is not an instance, so
-- a plan cannot stand on itself through the check.
--
-- The search keeps the results of an obligation for the ones after it. Such
-- a result can shorten a search that reaches the depth limit without it.
-- Thus an obligation that reaches the limit waits, and the search tries it
-- again when it has solved an obligation after it. The order of the fields
-- then does not decide which of them has the results of the others. The full
-- solver can take long to reach the limit, and it keeps no results for the
-- search. Thus it does not try an obligation while one before it waits.
simplifyObligations :: TcKinds -> DerivingEnv -> TcDerivingPlan -> [Pred] -> TcM (Either Obstacle [Pred])
simplifyObligations kinds environment owner obligations = do
  determined <- determineSignatureVariables environment owner obligations
  evalStateT (search (map Left determined)) (Searched Map.empty Map.empty)
  where
    -- The obligations are in their order: a 'Left' waits for its search, and
    -- a 'Right' has its context.
    search waiting = do
      outcomes <- searchEach False waiting
      case lefts outcomes of
        [] -> pure (Right (concat (rights outcomes)))
        failures@((_, obstacle) : _)
          | all tooDeep failures && progress -> search (map (first fst) outcomes)
          | otherwise -> pure (Left obstacle)
          where
            progress = or [True | (Left _, Right _) <- dropWhile (isRight . snd) (zip waiting outcomes)]
    searchEach _ [] = pure []
    searchEach oneWaits (Right context : rest) = (Right context :) <$> searchEach oneWaits rest
    searchEach oneWaits (Left predicate : rest) = do
      result <- searchOne oneWaits predicate
      case result of
        Left obstacle@(NoInstance _) -> pure [Left (predicate, obstacle)]
        Left obstacle -> (Left (predicate, obstacle) :) <$> searchEach True rest
        Right context -> (Right context :) <$> searchEach oneWaits rest
    searchOne oneWaits predicate = do
      lift clearDepthLimitHits
      result <- simplifyPredicate kinds environment owner predicate
      case result of
        Left obstacle
          | null (predTyVars predicate) ->
              if oneWaits
                then pure (Left (TooDeep predicate))
                else do
                  solved <- lift (solvesWithoutResidue (batchInstances environment owner) predicate)
                  pure (if solved then Right [] else Left obstacle)
        _ -> pure (simplifiedContext <$> result)
    tooDeep (_, obstacle) = case obstacle of
      TooDeep _ -> True
      NoInstance _ -> False

-- | A default signature can quantify variables that the class head does
-- not bind. GHC instantiates them with unification variables, and an
-- equality of the signature determines them. In @hpack@, the default
-- signature @forall d m. (Generic a, Rep a ~ D1 d m, Datatype d) => ...@
-- gives @Rep T ~ D1 d m@. The representation of @T@ determines @d@ and
-- @m@, and @Datatype d@ then names the metadata of @T@. Only the variables
-- that are not variables of the plan are determined. An equality that
-- determines all of its variables is removed.
determineSignatureVariables :: DerivingEnv -> TcDerivingPlan -> [Pred] -> TcM [Pred]
determineSignatureVariables environment owner = go
  where
    planVariables = map tvUnique (tcDerivingTyVars owner)
    go predicates = do
      step <- firstDetermined [] predicates
      case step of
        Nothing -> pure predicates
        Just (substitution, rest) -> go (map (applySubstPred substitution) rest)
    firstDetermined _ [] = pure Nothing
    firstDetermined before (predicate : after) =
      case predicate of
        EqPred {} | not (null (signatureVariables predicate)) -> do
          reduced <- reducePredFamilies (forwardPredFamilies (derivingEnvForwarded environment) predicate)
          case reduced of
            EqPred left right
              | Just substitution <- determining left right <|> determining right left ->
                  pure (Just (substitution, reverse before <> after))
            _ -> firstDetermined (predicate : before) after
        _ -> firstDetermined (predicate : before) after
    signatureVariables predicate = [tyVar | tyVar <- predTyVars predicate, tvUnique tyVar `notElem` planVariables]
    determining patternType target = do
      matched <- matchTypes [patternType] [target]
      -- A plan variable can match itself: @Wrap a d ~ Wrap a Int@ only
      -- determines @d@.
      let substitution = Map.filterWithKey (\unique ty -> not (isVariable unique ty)) matched
          isVariable unique ty = case ty of
            TcTyVar tyVar -> tvUnique tyVar == unique
            _ -> False
      if all (`notElem` planVariables) (Map.keys substitution) && not (Map.null substitution)
        then Just substitution
        else Nothing

-- | The other plans of the batch whose context is known, as instances with
-- that context. The names of their dictionaries only exist in the check.
batchInstances :: DerivingEnv -> TcDerivingPlan -> [InstanceInfo]
batchInstances environment owner =
  [ InstanceInfo
      { iiClass = tcDerivingClassTyCon plan,
        iiDictName = "$fDerivingTrial" <> T.pack (show index),
        iiDictOrigin = ("", ""),
        iiDictType = foldr TcForAllTy (TcQualTy context (TcTyCon (tcDerivingClassTyCon plan) (tcDerivingHeadTypes plan))) (tcDerivingTyVars plan),
        iiTyVars = tcDerivingTyVars plan,
        iiContext = context,
        iiHead = tcDerivingHeadTypes plan,
        iiHeadSynonyms = [],
        iiIncoherent = False
      }
  | (index, plan) <- zip [0 :: Int ..] (concatMap snd (MonoidMap.toList (derivingEnvPlans environment))),
    planKey plan /= planKey owner,
    Right context <- [knownContext plan]
  ]
  where
    knownContext plan =
      case tcDerivingContext plan of
        TcDerivingExplicitContext context -> Right context
        TcDerivingInferContext -> Map.findWithDefault (Left (NoInstance (planPredicate plan))) (planKey plan) (derivingEnvContexts environment)

-- | Whether the full solver solves a predicate completely, with the given
-- instances added. The check restores the type checker state, so it binds
-- no evidence, keeps no instance, and reports no error.
solvesWithoutResidue :: [InstanceInfo] -> Pred -> TcM Bool
solvesWithoutResidue extraInstances predicate = do
  saved <- getTcState
  mapM_ addInstance extraInstances
  errorsBefore <- currentErrorCount
  evidence <- freshEvVar
  result <- solveConstraints [mkWantedCt predicate evidence (InstOrigin "deriving") Nothing]
  errorsAfter <- currentErrorCount
  putTcState saved
  pure (null (srResidual result) && null (inertDicts (srInerts result)) && errorsAfter == errorsBefore)

-- | Simplify each predicate and concatenate the contexts, stopping at the
-- first predicate that cannot be simplified.
simplifyPredicates :: TcKinds -> DerivingEnv -> TcDerivingPlan -> [Pred] -> Search (Either Obstacle Simplified)
simplifyPredicates kinds environment owner = foldM step (Right mempty)
  where
    step (Left blocked) _ = pure (Left blocked)
    step (Right found) predicate = fmap (found <>) <$> simplifyPredicate kinds environment owner predicate

-- | Simplify one predicate to the context it needs from the plan's type
-- variables. The type family applications of the predicate are reduced
-- first, so that an instance head can match the representation they stand
-- for.
simplifyPredicate :: TcKinds -> DerivingEnv -> TcDerivingPlan -> Pred -> Search (Either Obstacle Simplified)
simplifyPredicate kinds environment owner rawPredicate = do
  reduced <- lift (reducePredFamilies (forwardPredFamilies (derivingEnvForwarded environment) rawPredicate))
  -- A constraint with a family head can reduce to a class predicate, as
  -- @VecElem V a@ with @type VecElem V = None@ reduces to @None a@.
  predicate <- lift (reclassifyIrreduciblePred reduced)
  wiring <- lift getWiring
  simplifyReducedPredicate wiring kinds environment owner predicate

simplifyReducedPredicate :: TcWiring -> TcKinds -> DerivingEnv -> TcDerivingPlan -> Pred -> Search (Either Obstacle Simplified)
simplifyReducedPredicate wiring kinds environment owner predicate
  | isBareVariablePredicate (tcDerivingTyVars owner) predicate = pure (Right (needsContext [predicate]))
  -- A quantified obligation, such as the superclass of @Eq1@, is
  -- simplified under its binders, as GHC does. The residue that mentions
  -- the bound variables cannot be a context predicate: the antecedents
  -- give it, or the check of the generated instance reports it. The
  -- residue that does not mention them goes into the context. Thus
  -- @forall e es. Sub e es => OneWay (Make h e) (Make h es)@ needs
  -- @Handle h@ from @instance (Handle h, Sub e es) => OneWay (Make h e)
  -- (Make h es)@.
  | QuantifiedPred variables _ consequent <- predicate = do
      let bound = owner {tcDerivingTyVars = tcDerivingTyVars owner <> variables}
          inner = environment {derivingEnvBound = Set.fromList (map tvUnique variables) <> derivingEnvBound environment}
          mentionsBound residue = any (`elem` variables) (predTyVars residue)
      result <- simplifyPredicate kinds inner bound consequent
      pure $ Right $ case result of
        Right found -> found {simplifiedContext = filter (not . mentionsBound) (simplifiedContext found)}
        Left _ -> mempty
  -- An instance context can hold an equality, as in @instance (a ~ Char)
  -- => IsString [a]@. When the head match makes the two sides the same
  -- type, the equality needs no context.
  | EqPred left right <- predicate,
    left == right =
      pure (Right mempty)
  -- A constraint family can reduce to a constraint tuple, as
  -- @NonEmptyString "_"@ of deriving-aeson reduces to @()@. The tuple holds
  -- when each of its components holds, and the empty tuple always holds.
  | IrredPred constraint@(TcTyCon tyCon _) <- predicate,
    isConstraintTupleTyCon kinds tyCon,
    Just components <- constraintTypeToPreds kinds constraint =
      simplifyPredicates kinds environment owner components
  -- The solver knows a type-level literal, as the @KnownSymbol "RuleId"@
  -- that the 'Datatype' instance of Generic metadata needs. No instance
  -- head matches it.
  | ClassPred classTyCon [TcTyLit literal] <- predicate,
    Just matchesSort <- typeLitClassSort wiring classTyCon,
    matchesSort literal =
      pure (Right mempty)
  | ClassPred typeableTyCon _ <- predicate,
    Just arguments <- typeableArguments predicate =
      simplifyPredicates kinds environment owner (map (ClassPred typeableTyCon . (: [])) arguments)
  -- The search found the predicate again below an instance that builds a
  -- new dictionary. The recursive dictionary gives the predicate, so it
  -- needs no context. Without this case, the search does not stop.
  | Set.member (Exact predicate) (derivingEnvVisiting environment) = pure (Right (Simplified [] (Set.singleton (Exact predicate))))
  | otherwise = lookupSearched (derivingEnvVisiting environment) searchKey >>= maybe search pure
  where
    searchKey =
      ( isNothing (derivingEnvGuardedContexts environment),
        Set.filter (`elem` map tvUnique (predTyVars predicate)) (derivingEnvBound environment),
        Exact predicate
      )
    -- Another alternative can give the predicate with fewer steps, thus
    -- one path that is too deep does not stop the search. But with two
    -- larger predicates at each step, there are 2^200 such paths.
    search = do
      hitsUsed <- lift depthLimitHitsUsed
      if hitsUsed || derivingEnvDepth environment >= reductionDepthLimit
        then do
          lift countDepthLimitHit
          pure (Left (TooDeep predicate))
        else do
          hitsBefore <- lift getDepthLimitHits
          existing <- lift (mapM withInstanceKinds matchingExisting)
          matched <- firstSuccessful (map simplifyExisting (concat existing) <> map simplifyDerived matchingDerived)
          hitsAfter <- lift getDepthLimitHits
          -- Where the depth limit stopped a part of the search, a shorter
          -- path to the predicate can have another result. Thus the
          -- search does not keep this result. The limit on the hits bounds
          -- the time of such parts.
          let complete = hitsAfter == hitsBefore
              failed obstacle = do
                when complete (recordObstacle searchKey obstacle)
                pure (Left obstacle)
              succeeded found
                | complete = Right <$> recordSimplified searchKey found
                | otherwise = pure (Right (closeCycle (Exact predicate) found))
          case matched of
            Right found -> succeeded found
            Left obstacles
              | tooDeep, not complete -> failed (TooDeep predicate)
              | isAdmissibleContextPredicate owner predicate -> succeeded (needsContext [predicate])
              -- The depth limit stopped the context of a derived instance
              -- that the predicate needs. That deriving clause has an
              -- error, thus the case above can keep the predicate.
              | tooDeep -> failed (TooDeep predicate)
              | otherwise -> failed (NoInstance predicate)
              where
                tooDeep = or [True | TooDeep _ <- obstacles]
    deeper = environment {derivingEnvDepth = derivingEnvDepth environment + 1}
    -- Only a class predicate has instances and deriving plans.
    classKeys = [tyConKey classTyCon | ClassPred classTyCon _ <- [predicate]]
    matchingExisting =
      [ (instanceInfo, substitution)
      | ClassPred classTyCon _ <- [predicate],
        instanceInfo <- instanceEnvForClassArguments classTyCon (predArguments predicate) (derivingEnvInstances environment),
        Just substitution <- [matchTypes (iiHead instanceInfo) (predArguments predicate)]
      ]
    matchingDerived =
      [ (candidate, substitution)
      | classKey <- classKeys,
        candidate <- MonoidMap.get classKey (derivingEnvPlans environment),
        Just substitution <- [matchTypes (tcDerivingHeadTypes candidate) (predArguments predicate)]
      ]
    -- The head match binds only type variables. The kinds of the matched
    -- types bind the implicit kind variables of the instance, such as @k@
    -- in @instance (Typeable k, Typeable (a :: k)) => Data (Fixed a)@.
    withInstanceKinds (instanceInfo, substitution) =
      maybe [] (\kinded -> [(instanceInfo, kinded)]) <$> matchInstanceKinds (iiTyVars instanceInfo) substitution
    simplifyExisting (instanceInfo, substitution) = do
      context <- lift (improveContextVariables instanceInfo substitution)
      simplifyPredicates kinds (visiting guardedEnvironment) owner context
    guardedEnvironment =
      case derivingEnvGuardedContexts environment of
        Nothing -> deeper
        Just contexts -> deeper {derivingEnvContexts = contexts, derivingEnvGuardedContexts = Nothing}
    visiting env = env {derivingEnvVisiting = Set.insert (Exact predicate) (derivingEnvVisiting env)}
    simplifyDerived (candidate, substitution) =
      case candidateContext candidate of
        Left (NoInstance _) -> pure (Left (NoInstance predicate))
        Left (TooDeep _) -> pure (Left (TooDeep predicate))
        Right context -> simplifyPredicates kinds (derivedEnvironment candidate) owner (map (applySubstPred substitution) context)
    -- Only a structural instance builds a new dictionary. A reused instance
    -- would stand on itself in a cycle.
    derivedEnvironment candidate
      | reusesInstance (tcDerivingStrategy candidate) = deeper
      | otherwise = visiting deeper
    candidateContext candidate =
      case tcDerivingContext candidate of
        TcDerivingExplicitContext context -> Right context
        TcDerivingInferContext ->
          case Map.lookup (planKey candidate) (derivingEnvContexts environment) of
            Just context -> context
            Nothing -> Left (NoInstance predicate)

-- | The context of a matched instance. The head match binds only the
-- variables of the head. A variable of the context that the head does not
-- bind can be determined by a functional dependency, as the @isRecord@
-- variable of the aeson instance @(IsRecord f isRecord, ConsToJSON' enc
-- arity f isRecord) => ConsToJSON enc arity f@. GHC finds such a variable
-- by improvement, and then selects the instance of the next predicate with
-- it. Thus each such variable gets the type that the improvement of the
-- solver gives. A variable that the improvement does not determine stays.
-- The improvement restores the type checker state, so it keeps no meta
-- variable.
improveContextVariables :: InstanceInfo -> Map Unique TcType -> TcM [Pred]
improveContextVariables instanceInfo substitution
  | null unbound = pure context
  | otherwise = do
      saved <- getTcState
      metas <- mapM (freshMetaTvOfKind . applySubst substitution . tvKind) unbound
      let withMetas = Map.fromList (zip (map tvUnique unbound) metas) `Map.union` substitution
          wanteds = map (applySubstPred withMetas) (iiContext instanceInfo)
      constraints <- mapM (\predicate -> (\evidence -> mkWantedCt predicate evidence (InstOrigin "deriving") Nothing) <$> freshEvVar) wanteds
      let improve rounds = do
            changed <- improveFunDeps [] constraints
            when (changed && rounds > (1 :: Int)) (improve (rounds - 1))
      improve improvementRounds
      solved <- mapM zonkType metas
      putTcState saved
      let determined =
            Map.fromList
              [ (tvUnique variable, ty)
              | (variable, ty) <- zip unbound solved,
                not (typeMentionsMeta ty)
              ]
      pure (map (applySubstPred (determined `Map.union` substitution)) (iiContext instanceInfo))
  where
    context = map (applySubstPred substitution) (iiContext instanceInfo)
    unbound = [variable | variable <- iiTyVars instanceInfo, tvUnique variable `Map.notMember` substitution, any ((variable `elem`) . predTyVars) (iiContext instanceInfo)]
    -- Each round can determine a variable that the next round needs.
    improvementRounds = length unbound + 1

-- | The first alternative that succeeds, trying them in order, or the errors
-- of all alternatives.
firstSuccessful :: (Monad m) => [m (Either error value)] -> m (Either [error] value)
firstSuccessful alternatives =
  case alternatives of
    [] -> pure (Left [])
    alternative : rest -> do
      result <- alternative
      case result of
        Left failure -> first (failure :) <$> firstSuccessful rest
        Right value -> pure (Right value)

anyClassObligations :: TcKinds -> TcDerivingPlan -> [Pred]
anyClassObligations kinds plan =
  mapMaybe
    (constraintTypeToPred kinds . applySubst substitution . tcDictBinderType)
    (tcDerivingClassSuperClasses plan)
    <> concat
      [ map (applySubstPred substitution) predicates
      | (methodName, predicates) <- tcDerivingDefaultSignatures plan,
        methodName `elem` tcDerivingDefaultMethods plan
      ]
  where
    substitution =
      Map.fromList
        [ (tvUnique tyVar, headType)
        | (tyVar, headType) <- zip (tcDerivingClassTyVars plan) (tcDerivingHeadTypes plan)
        ]

-- | The classes that the fields of a functor-like plan need at the types
-- that stand between them and the last datatype parameter.
functorialObligations :: TcKinds -> FunctionFields -> TcDerivingPlan -> Either String [Pred]
functorialObligations kinds functions plan = do
  uses <- functorialFieldUses kinds functions plan
  pure (nubBy equalPred (concatMap (fieldUseObligations (tcDerivingClassTyCon plan)) (concat uses)))

-- | What every field of every constructor of a functor-like plan does with
-- the last datatype parameter.
functorialFieldUses :: TcKinds -> FunctionFields -> TcDerivingPlan -> Either String [[FieldUse]]
functorialFieldUses kinds functions plan = do
  (parameter, fields) <- stockFunctorialFields plan
  mapM (mapM (fieldUse kinds mechanism functions parameter)) fields
  where
    mechanism = "stock " <> T.unpack (tcDerivingClassName plan) <> " deriving"

-- | The parameter a functor-like plan is derived over and the field types
-- of every constructor, with the parameters the instance head keeps
-- instantiated to it. The head must drop exactly the last parameter: a
-- class such as @Functor@ takes a type of one argument, so an instance for
-- a datatype of no parameters, or one that leaves more than one out, has no
-- position to map over.
stockFunctorialFields :: TcDerivingPlan -> Either String (TyVarId, [[TcType]])
stockFunctorialFields plan = do
  dataType <-
    maybe
      (Left (mechanism <> " requires checked datatype metadata"))
      Right
      (tcDerivingDataType plan)
  targetArguments <- targetTypeArguments mechanism dataType plan
  validateStockDataType plan dataType
  parameter <-
    case drop (length targetArguments) (dtiTyVars dataType) of
      [parameter] -> Right parameter
      _ -> Left (mechanism <> " requires a datatype whose last parameter the instance head leaves out")
  let substitution =
        Map.fromList
          [ (tvUnique tyVar, argument)
          | (tyVar, argument) <- zip (dtiTyVars dataType) targetArguments
          ]
  pure
    ( parameter,
      [ [applySubst substitution (dcfiType field) | field <- dciFields constructor]
      | constructor <- dtiConstructors dataType
      ]
    )
  where
    mechanism = "stock " <> T.unpack (tcDerivingClassName plan) <> " deriving"

-- | The field types of every constructor of a stock deriving target, with
-- the datatype parameters instantiated to the instance head.
stockFieldTypes :: TcDerivingPlan -> Either String [[TcType]]
stockFieldTypes plan = do
  dataType <-
    maybe
      (Left (mechanism <> " requires checked datatype metadata"))
      Right
      (tcDerivingDataType plan)
  targetArguments <- targetTypeArguments mechanism dataType plan
  validateStockDataType plan dataType
  let substitution = headSubstitution dataType targetArguments
  pure
    [ [applySubst substitution (dcfiType field) | field <- dciFields constructor]
    | constructor <- dtiConstructors dataType
    ]
  where
    mechanism = "stock " <> T.unpack (tcDerivingClassName plan) <> " deriving"

-- | The representation type of a newtype deriving target: the field type
-- of the newtype constructor, eta-reduced over the datatype parameters
-- that the instance head leaves out.
newtypeRepresentation :: TcDerivingPlan -> Either String TcType
newtypeRepresentation plan = do
  dataType <-
    maybe
      (Left "newtype deriving requires checked datatype metadata")
      Right
      (tcDerivingDataType plan)
  constructor <-
    case (dtiFlavor dataType, dtiConstructors dataType) of
      (NewtypeTyCon, [constructor]) -> Right constructor
      _ -> Left "newtype deriving requires a newtype declaration"
  field <-
    case dciFields constructor of
      [field] -> Right (dcfiType field)
      _ -> Left "newtype deriving requires a newtype with one field"
  targetArguments <- targetTypeArguments "newtype deriving" dataType plan
  let supplied = length targetArguments
      substitution = headSubstitution dataType targetArguments
      -- The substitution also changes the kinds of the parameters in the
      -- field type. In @newtype Rec1 (f :: k -> Type) (p :: k)@, the
      -- dropped @p@ gets the kind of the instance. Give the dropped
      -- parameters the same kinds, so that they match the field type.
      dropped =
        [ setTyVarKind (applySubst substitution (tvKind tyVar)) tyVar
        | tyVar <- drop supplied (dtiTyVars dataType)
        ]
  case etaReduce dropped (applySubst substitution field) of
    Just representation
      | not (any (`elem` typeTyVars representation) dropped) -> Right representation
    _ -> Left "newtype deriving cannot eta-reduce the representation type to the instance head"

-- | The substitution from the datatype parameters to the instance head
-- arguments. The kind variables of the datatype get the kinds of the
-- arguments too. In @deriving instance Eq (POP f xss)@ for @newtype POP (f
-- :: k -> Type) (xss :: [[k]])@, the instance has its own kind variable,
-- and the field type @NP (NP f) xss@ must use it, not the @k@ of the
-- declaration.
headSubstitution :: DataTypeInfo -> [TcType] -> Map Unique TcType
headSubstitution dataType targetArguments =
  Map.union typeSubstitution kindSubstitution
  where
    pairs = zip (dtiTyVars dataType) targetArguments
    typeSubstitution = Map.fromList [(tvUnique tyVar, argument) | (tyVar, argument) <- pairs]
    parameters = Map.keysSet typeSubstitution
    -- Only a type variable argument tells its kind here. A kind variable
    -- that is also a parameter is in the type substitution already.
    kindSubstitution =
      Map.filterWithKey
        (\unique _ -> unique `notElem` parameters)
        ( foldl
            (\current (tyVar, argument) -> maybe current (`Map.union` current) (argumentKindMatch tyVar argument))
            Map.empty
            pairs
        )
    argumentKindMatch tyVar argument =
      case argument of
        TcTyVar argumentVar -> matchTypes [tvKind tyVar] [tvKind argumentVar]
        _ -> Nothing

-- | Remove trailing arguments that are exactly the given type variables.
etaReduce :: [TyVarId] -> TcType -> Maybe TcType
etaReduce [] ty = Just ty
etaReduce tyVars ty =
  case (ty, last tyVars) of
    (TcAppTy function (TcTyVar argument), expected)
      | argument == expected -> etaReduce (init tyVars) function
    (TcTyConApp tyCon kindArguments arguments, expected)
      | not (null arguments),
        TcTyVar argument <- last arguments,
        argument == expected ->
          etaReduce (init tyVars) (TcTyConApp tyCon kindArguments (init arguments))
    -- A function type @a -> r@ is the application @(->) a r@.
    (TcFunTy domain (TcTyVar result), expected)
      | result == expected -> etaReduce (init tyVars) (TcAppTy TcArrowTy domain)
    _ -> Nothing

-- | The arguments the instance head applies the target type constructor to.
-- A head may apply fewer arguments than the datatype has parameters.
targetTypeArguments :: String -> DataTypeInfo -> TcDerivingPlan -> Either String [TcType]
targetTypeArguments mechanism dataType plan =
  case reverse (tcDerivingHeadTypes plan) of
    target : _
      | (constructor, appliedArguments) <- collectTypeApplications target,
        Just (tyCon, supplied) <- case constructor of
          TcTyCon tyCon arguments -> Just (tyCon, arguments)
          TcKindedTyCon tyCon _ -> Just (tyCon, [])
          _ -> Nothing,
        let arguments = supplied <> appliedArguments,
        tyConKey tyCon == tyConKey (dtiTyCon dataType),
        length arguments <= length (dtiTyVars dataType) ->
          Right arguments
    _ -> Left (mechanism <> " target does not match its checked datatype metadata")

-- | Standalone Eq, Ord, Show, Read, and Lift methods use constructor evidence
-- through the ordinary instance checker. A standalone Read instance builds
-- each value at the instance head, so the checker also proves the
-- constructor equalities, as GHC does. Standalone Functor, Foldable, and Traversable
-- methods do the same for existential and constrained constructors. A
-- refined GADT result stays unsupported for them, because a derived method
-- cannot change a refined index. Other plans keep the constructor
-- restrictions.
validateStockDataType :: TcDerivingPlan -> DataTypeInfo -> Either String ()
validateStockDataType plan dataType
  | dtiFlavor dataType `notElem` [DataTyCon, NewtypeTyCon] =
      Left (mechanism <> " requires a data or newtype declaration")
  | null constructors,
    stockClassMethodsOf (tcDerivingClassName plan) `notElem` map Just emptyDataClasses =
      Left (mechanism <> " does not yet support empty data declarations")
  | not checksExistentialEvidence,
    not (all (null . dciExTyVars) constructors) =
      Left (mechanism <> " does not yet support existential constructors")
  | not checksExistentialEvidence,
    not (all (\constructor -> null (dciTheta constructor) || null (dciFields constructor)) constructors) =
      Left (mechanism <> " does not yet support constrained constructors")
  | not checksConstructorEvidence,
    any (isNothing . (\constructor -> matchTypes [dciResTy constructor] [expectedResult])) constructors =
      Left (mechanism <> " does not yet support refined GADT result types")
  | otherwise = Right ()
  where
    mechanism = "stock " <> T.unpack (tcDerivingClassName plan) <> " deriving"
    checksConstructorEvidence =
      tcDerivingStandalone plan
        && stockClassMethodsOf (tcDerivingClassName plan) `elem` [Just StockEqMethods, Just StockOrdMethods, Just StockShowMethods, Just StockReadMethods, Just StockLiftMethods, Just StockDataMethods]
    checksExistentialEvidence =
      checksConstructorEvidence
        || ( tcDerivingStandalone plan
               && stockClassMethodsOf (tcDerivingClassName plan) `elem` [Just StockFunctorMethods, Just StockFoldableMethods, Just StockTraversableMethods]
           )
    constructors = dtiConstructors dataType
    expectedResult = TcTyCon (dtiTyCon dataType) (map TcTyVar (dtiTyVars dataType))
    -- An empty datatype has a Generic representation, @V1@, a Data instance
    -- with no constructors, and a Lift instance with an empty case, as in
    -- GHC. Functor and Traversable take the value apart with an empty case,
    -- and Foldable folds no elements. As with GHC EmptyDataDeriving, Eq and
    -- Ord compare equal, Show takes the value apart with an empty case, and
    -- Read always fails.
    emptyDataClasses =
      [ StockEqMethods,
        StockOrdMethods,
        StockShowMethods,
        StockReadMethods,
        StockGenericMethods,
        StockDataMethods,
        StockLiftMethods,
        StockFunctorMethods,
        StockFoldableMethods,
        StockTraversableMethods
      ]

moduleDerivingPlans :: Module -> [TcDerivingPlan]
moduleDerivingPlans = concatMap declDerivingPlans . moduleDecls

declDerivingPlans :: Decl -> [TcDerivingPlan]
declDerivingPlans decl =
  case decl of
    DeclSourceSpan _ inner -> declDerivingPlans inner
    DeclTc _ inner -> declDerivingPlans inner
    DeclError _ inner -> declDerivingPlans inner
    DeclData dataDecl -> concatMap derivingPlans (dataDeclDeriving dataDecl)
    DeclNewtype newtypeDecl -> concatMap derivingPlans (newtypeDeclDeriving newtypeDecl)
    DeclDataFamilyInst familyInst -> concatMap derivingPlans (dataFamilyInstDeriving familyInst)
    DeclStandaloneDeriving derivingDecl -> maybeToList (standaloneDerivingPlan derivingDecl)
    _ -> []

replaceModulePlans :: [TcDerivingPlan] -> Module -> Module
replaceModulePlans plans modu =
  modu {moduleDecls = map replaceDecl (moduleDecls modu)}
  where
    replaceDecl decl =
      case decl of
        DeclSourceSpan annotation inner -> DeclSourceSpan annotation (replaceDecl inner)
        DeclTc info inner -> DeclTc info (replaceDecl inner)
        DeclError err inner -> DeclError err (replaceDecl inner)
        DeclData dataDecl -> DeclData dataDecl {dataDeclDeriving = map replaceClause (dataDeclDeriving dataDecl)}
        DeclNewtype newtypeDecl -> DeclNewtype newtypeDecl {newtypeDeclDeriving = map replaceClause (newtypeDeclDeriving newtypeDecl)}
        DeclDataFamilyInst familyInst -> DeclDataFamilyInst familyInst {dataFamilyInstDeriving = map replaceClause (dataFamilyInstDeriving familyInst)}
        DeclStandaloneDeriving derivingDecl -> DeclStandaloneDeriving derivingDecl {standaloneDerivingPlan = replacePlan <$> standaloneDerivingPlan derivingDecl}
        _ -> decl
    replaceClause clause = clause {derivingPlans = map replacePlan (derivingPlans clause)}
    replacePlan original =
      fromMaybe original (find ((== planKey original) . planKey) plans)

type PlanKey = (TyCon, [TcType])

planKey :: TcDerivingPlan -> PlanKey
planKey plan = (tcDerivingClassTyCon plan, tcDerivingHeadTypes plan)

planPredicate :: TcDerivingPlan -> Pred
planPredicate plan = ClassPred (tcDerivingClassTyCon plan) (tcDerivingHeadTypes plan)

predArguments :: Pred -> [TcType]
predArguments predicate =
  case predicate of
    ClassPred _ arguments -> arguments
    EqPred left right -> [left, right]
    QuantifiedPred _ antecedents consequent -> concatMap predArguments antecedents <> predArguments consequent
    IParamPred _ payload -> [payload]
    IrredPred constraint -> [constraint]

typeableArguments :: Pred -> Maybe [TcType]
typeableArguments predicate =
  case predicate of
    ClassPred classTyCon [ty]
      | tyConName classTyCon == "Typeable" ->
          case ty of
            TcTyCon _ arguments -> Just arguments
            TcKindedTyCon {} -> Just []
            TcFunTy argument result -> Just [argument, result]
            TcTyVar {} -> Nothing
            TcMetaTv {} -> Nothing
            TcArrowTy -> Nothing
            TcTyLit {} -> Nothing
            TcForAllTy {} -> Nothing
            TcQualTy {} -> Nothing
            TcAppTy {} -> Nothing
    _ -> Nothing

isBareVariablePredicate :: [TyVarId] -> Pred -> Bool
isBareVariablePredicate tyVars predicate =
  case predicate of
    ClassPred _ arguments ->
      not (null arguments)
        && all isPlanTyVar arguments
    EqPred {} -> False
    QuantifiedPred {} -> False
    IParamPred {} -> False
    IrredPred {} -> False
  where
    isPlanTyVar (TcTyVar tyVar) = tyVar `elem` tyVars
    isPlanTyVar _ = False

isAdmissibleContextPredicate :: TcDerivingPlan -> Pred -> Bool
isAdmissibleContextPredicate plan predicate =
  not (null mentionedVariables)
    && all (`elem` tcDerivingTyVars plan) mentionedVariables
    && maybe True (not . predicateMentionsTyCon predicate) (derivedTargetTyCon plan)
  where
    mentionedVariables = predTyVars predicate

derivedTargetTyCon :: TcDerivingPlan -> Maybe Text
derivedTargetTyCon plan =
  case reverse (tcDerivingHeadTypes plan) of
    target : _ -> typeHeadTyCon target
    [] -> Nothing

typeHeadTyCon :: TcType -> Maybe Text
typeHeadTyCon ty =
  case ty of
    TcTyCon tyCon _ -> Just (tyConName tyCon)
    TcKindedTyCon tyCon _ -> Just (tyConName tyCon)
    TcAppTy function _ -> typeHeadTyCon function
    _ -> Nothing

predicateMentionsTyCon :: Pred -> Text -> Bool
predicateMentionsTyCon predicate name =
  any (typeMentionsTyCon name) (predArguments predicate)

typeMentionsTyCon :: Text -> TcType -> Bool
typeMentionsTyCon name ty =
  case ty of
    TcTyVar {} -> False
    TcMetaTv {} -> False
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon tyCon kindArguments -> tyConName tyCon == name || any (typeMentionsTyCon name) kindArguments
    TcTyConApp tyCon kindArguments arguments -> tyConName tyCon == name || any (typeMentionsTyCon name) kindArguments || any (typeMentionsTyCon name) arguments
    TcFunTy argument result -> typeMentionsTyCon name argument || typeMentionsTyCon name result
    TcForAllTy _ body -> typeMentionsTyCon name body
    TcQualTy predicates body -> any (`predicateMentionsTyCon` name) predicates || typeMentionsTyCon name body
    TcAppTy function argument -> typeMentionsTyCon name function || typeMentionsTyCon name argument

predTyVars :: Pred -> [TyVarId]
predTyVars predicate =
  case predicate of
    QuantifiedPred variables antecedents consequent ->
      filter (`notElem` variables) (nub (concatMap predTyVars antecedents <> predTyVars consequent))
    _ -> nub (concatMap typeTyVars (predArguments predicate))

typeTyVars :: TcType -> [TyVarId]
typeTyVars ty =
  case ty of
    TcTyVar tyVar -> [tyVar]
    TcMetaTv {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcKindedTyCon _ kindArguments -> concatMap typeTyVars kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap typeTyVars kindArguments <> concatMap typeTyVars arguments
    TcFunTy argument result -> typeTyVars argument <> typeTyVars result
    TcForAllTy tyVar body -> filter (/= tyVar) (typeTyVars body)
    TcQualTy predicates body -> concatMap predTyVars predicates <> typeTyVars body
    TcAppTy function argument -> typeTyVars function <> typeTyVars argument
