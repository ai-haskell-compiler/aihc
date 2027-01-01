-- | The records of the constraint solver: its limits, its reductions, and
-- its proofs.
module Aihc.Tc.Monad.Solver
  ( useFunDepFuel,
    useInjectivityFuel,
    injectivityFuelUsed,
    recordReductionOverflow,
    forgetReductionOverflow,
    hasReductionOverflow,
    reductionOverflowed,
    clearDepthLimitHits,
    countDepthLimitHit,
    depthLimitReached,
    getDepthLimitHits,
    depthLimitHitsUsed,
    resetFunDepFuel,
    lookupGivenReductions,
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
    lookupGivenClosure,
    recordGivenClosure,
    lookupGivenNormalRules,
    recordGivenNormalRules,
    lookupSearchRules,
    recordSearchRules,
    recordGivenReductions,
    lookupSolvedDict,
    isFailedDict,
    recordFailedDict,
    isFailedGivenProof,
    recordFailedGivenProof,
    lookupGivenRewrites,
    recordGivenRewrites,
    numberGivens,
    lookupGivenSet,
    lookupLargestGivenSubset,
    recordGivenSet,
    lookupGivenParts,
    recordGivenParts,
    clearFailedDicts,
    lookupRecursiveGroup,
    getRecursiveGroup,
    setRecursiveGroup,
    addRecursiveGroupBinding,
    recordSolvedDict,
    deferTopLevelCts,
    getTopLevelDeferredCts,
    takeTopLevelDeferredCts,
  )
where

import Aihc.Tc.Constraint (Ct (..))
import Aihc.Tc.Evidence
import Aihc.Tc.Monad.State
  ( ClosureReductions (..),
    GivenClosure (..),
    GivenSearch (..),
    GivenSet (..),
    TcDeclarations (..),
    TcM (..),
    TcState (..),
    TcTables (..),
    funDepFuel,
    getsDeclarations,
    getsTables,
    injectivityFuel,
    modifyDeclarations,
    modifyTables,
  )
import Aihc.Tc.Types
import Control.Monad (unless, when)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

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
