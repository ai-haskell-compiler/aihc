{-# LANGUAGE UnboxedTuples #-}

-- | The metavariables, the skolems, and their levels.
module Aihc.Tc.Monad.Meta
  ( freshMetaTv,
    freshMetaTvOfKind,
    freshSkolemTv,
    freshSkolemTvOfKind,
    setSkolemLevel,
    skolemEscapes,
    getUniqueBoundary,
    writeMetaTv,
    readMetaTv,
    readMetaTvKind,
    recordMetaLevel,
    adoptMetaLevels,
    promoteTypes,
    getTcLevel,
    pushTcLevel,
    readMetaTvLevel,
    isOuterMeta,
    withMetaProgress,
    forgetSkolemEscapes,
    isUntouchableMeta,
    isOutsideSkolemScope,
    cycleBreaker,
    getCycleBreakers,
    withCycleBreakers,
    readSkolemLevel,
    recordMatchSkolems,
    isMatchSkolem,
    withoutUntouchables,
    inImplication,
    withGivenEqualityScope,
    trackKindMeta,
    isTrackedKindMeta,
    deferKindMeta,
    takeDeferredKindMetas,
  )
where

import Aihc.Tc.Constraint (TcLevel (..))
import Aihc.Tc.Monad.State
  ( MetaVar (..),
    TcDeclarations (..),
    TcEnv (..),
    TcM (..),
    TcState (..),
    TcTables (..),
    asks,
    freshUnique,
    getKinds,
    getsDeclarations,
    getsTcState,
    local,
    modifyDeclarations,
    modifyTables,
    modifyTcState,
  )
import Aihc.Tc.Types
import Control.Monad (unless, when)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)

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
              tcsTrackedKindMetas = IntSet.insert kindKey (tcsTrackedKindMetas state),
              tcsMetas = IntMap.insert key (MetaVar level (TcMetaTv (Unique kindKey))) (IntMap.insert kindKey (MetaVar level (typeKind kinds)) (tcsMetas state))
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
              tcsMetas = IntMap.insert key (MetaVar level kind) (tcsMetas state)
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
      metas = tcsMetas s
   in case IntMap.lookup key metas of
        Just (MetaVar level _) ->
          let (metas', escaped) = promoteLevels key level s ty (metas, tcsEscapedSkolems s)
           in s {tcsMetaSolutions = solutions, tcsLowestSolvedMeta = lowest, tcsMetas = metas', tcsEscapedSkolems = escaped}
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
promoteLevels :: Int -> Int -> TcState -> TcType -> (IntMap MetaVar, IntMap IntSet) -> (IntMap MetaVar, IntMap IntSet)
promoteLevels solvedKey level state = goType IntSet.empty
  where
    goType bound ty acc@(metas, escaped) =
      case ty of
        TcMetaTv (Unique key) ->
          case IntMap.lookup key (tcsMetaSolutions state) of
            Just solution -> goType bound solution acc
            Nothing -> case IntMap.lookup key metas of
              Just (MetaVar oldLevel kind)
                | oldLevel > level ->
                    goType bound kind (IntMap.insert key (MetaVar level kind) metas, escaped)
              _ -> acc
        TcTyVar variable ->
          let Unique key = tvUnique variable
              escaped'
                | IntSet.notMember key bound,
                  Just skolemLevel <- IntMap.lookup key (tcsSkolemLevels state),
                  skolemLevel > level =
                    IntMap.insertWith IntSet.union key (IntSet.singleton solvedKey) escaped
                | otherwise = escaped
           in goType bound (tvKind variable) (metas, escaped')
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

-- | Look up the current solution for a meta-variable.
readMetaTv :: Unique -> TcM (Maybe TcType)
readMetaTv (Unique key) = getsTcState $ \s ->
  IntMap.lookup key (tcsMetaSolutions s)

readMetaTvKind :: Unique -> TcM TcType
readMetaTvKind (Unique key) = do
  kinds <- getKinds
  getsTcState $ maybe (typeKind kinds) metaKind . IntMap.lookup key . tcsMetas

-- | Give a new meta-variable the level of the current scope.
recordMetaLevel :: Unique -> TcM ()
recordMetaLevel (Unique key) = do
  kinds <- getKinds
  TcLevel level <- getTcLevel
  modifyTcState $ \state -> state {tcsMetas = setMetaLevel kinds level key (tcsMetas state)}

-- | Set the level of a meta-variable and keep its kind. A meta-variable
-- with no recorded kind has the kind 'Type'.
setMetaLevel :: TcKinds -> Int -> Int -> IntMap MetaVar -> IntMap MetaVar
setMetaLevel kinds level key metas =
  IntMap.insert key (MetaVar level (maybe (typeKind kinds) metaKind (IntMap.lookup key metas))) metas

-- | Move open meta-variables of an enclosing scope to the current scope.
-- A partial signature needs this. The header phase checks the signature
-- before the binding group of its binder exists, but its wildcards belong
-- to that group, as in GHC.
adoptMetaLevels :: [Unique] -> TcM ()
adoptMetaLevels metas = do
  kinds <- getKinds
  TcLevel level <- getTcLevel
  modifyTcState $ \state ->
    let adopted = [key | Unique key <- metas, IntMap.notMember key (tcsMetaSolutions state), maybe 0 metaLevel (IntMap.lookup key (tcsMetas state)) < level]
     in state {tcsMetas = foldr (setMetaLevel kinds level) (tcsMetas state) adopted}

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
    let promote ty recorded = fst (promoteLevels 0 level state ty (recorded, IntMap.empty))
     in state {tcsMetas = foldr promote (tcsMetas state) types}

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
readMetaTvLevel (Unique key) = getsTcState $ TcLevel . maybe 0 metaLevel . IntMap.lookup key . tcsMetas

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

trackKindMeta :: Unique -> TcM ()
trackKindMeta (Unique key) =
  modifyTcState $ \state ->
    state {tcsTrackedKindMetas = IntSet.insert key (tcsTrackedKindMetas state)}

isTrackedKindMeta :: Unique -> TcM Bool
isTrackedKindMeta (Unique key) =
  getsTcState $ IntSet.member key . tcsTrackedKindMetas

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
