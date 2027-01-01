-- | The constraints that remain after the check of a local group, and the
-- schemes of its binders.
module Aihc.Tc.Generate.Bind.Residual
  ( partitionGroupEqualities,
    proveBranchEqualities,
    generalizedBinders,
    LocalResiduals (..),
    ShapeContext (..),
    partitionLocalResiduals,
  )
where

import Aihc.Tc.Condition (allM)
import Aihc.Tc.Constraint
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..))
import Aihc.Tc.Generalize (GroupQuantification (..), collectMetaVars, generalizeGroupAndCommit, predMetaVars, quantifiableEquality, substMetasPred)
import Aihc.Tc.Generate.Bind.Group (DeclGroup (..), localSchemeBinder, reachableKindMetas, restrictedBinderKeys)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), floatableWanteds, implicationResiduals, partitionTrappedCts, removeImplicationWanteds, solveConstraints)
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), reduceByInstance, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (splitStuckEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax (Decl (..), Match (..), UnqualifiedName (..), ValueDecl (..), peelDeclSourceSpan)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (filterM, forM, forM_, unless)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (partitionEithers)
import Data.List (partition)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

-- | The equalities without givens of a local group that the group can solve,
-- and the other constraints.
--
-- An equality that mentions a meta variable of an enclosing monomorphic
-- local binder waits. The group can be in a GADT branch, and such a branch
-- does not fix that meta variable (see 'solvePatternBranch'). In @let u o =
-- failWith (k o) in case p of PStr -> let a = ... Nothing -> u [] ... in a; _
-- -> u []@, the group of @a@ would otherwise fix the result type of @u@ to
-- @String@ under the given @r ~ String@. The last branch fixes it to @r@.
partitionGroupEqualities :: [Ct] -> TcM ([Ct], [Ct])
partitionGroupEqualities cts = do
  outerTypes <- monoLocalBinderTypes >>= mapM zonkType
  let outerMetas = Set.fromList (concatMap collectMetaVars outerTypes)
      plainEquality ct predicate = case predicate of
        EqPred {} -> null (ctBranchGivens ct) && not (any (`Set.member` outerMetas) (predMetaVars predicate))
        _ -> False
  tagged <- forM cts $ \ct -> do
    predicate <- zonkPred (ctPred ct)
    pure (if plainEquality ct predicate then Left ct else Right ct)
  pure (partitionEithers tagged)

-- | Solve the equalities without givens of a local group, then solve each
-- branch equality. As in GHC, a branch does not fix a meta variable of the
-- enclosing scope. These are the meta variables of the result type of the
-- branch (see 'ctBranchOuterMetas'), and the meta variables that the
-- environment and the binders of the group mention. Thus the solve of a
-- branch equality must keep each such meta variable a distinct meta
-- variable. It can fix a meta variable of the branch only, as the type of
-- a method in the branch. In @showText x = case ... of Just Refl -> x@,
-- the solve would fix the type of @x@, which the binder mentions. If a
-- solve fails, or fixes an outer meta variable, go back to the state
-- before the solve, and give 'False'.
--
-- The other constraints that left a branch with its givens must then have
-- a solution too. The group does not abstract over them. A given such as
-- @b ~ Int@, with the meta variable @b@, does not yet rewrite a wanted
-- @Num b@ to @Num Int@. Thus the group with such a wanted stays
-- monomorphic, as before. The solve of these constraints has the same
-- check of the outer meta variables. A functional dependency or a
-- constraint family with a given of the branch can also fix one.
proveBranchEqualities :: [TcType] -> [Ct] -> [Ct] -> TcM Bool
proveBranchEqualities groupTypes otherCts branchEqualities = do
  before <- saveTcSnapshot
  _ <- solveConstraints [ct | ct <- otherCts, isPlainEquality ct]
  equalitiesProved <- allM (solveKeepingOuterMetas . pure) branchEqualities
  proved <-
    if equalitiesProved
      then solveKeepingOuterMetas [ct | ct <- otherCts, not (null (ctBranchGivens ct))]
      else pure False
  unless proved (restoreTcSnapshot before)
  pure proved
  where
    isPlainEquality ct = case ctPred ct of
      EqPred {} -> null (ctBranchGivens ct)
      _ -> False
    -- Solve the constraints completely, and keep each outer meta variable
    -- a distinct meta variable. The outer meta variables are the meta
    -- variables of the types of the group, and the meta variables of the
    -- constraints that have a lower level than the group.
    --
    -- The solver can solve an equality with an outer meta variable by a
    -- unification, and not with the givens. GHC uses the given. In @cheat
    -- p = case p of PAssign _ _ -> empty; _ -> dflt p@ with @PAssign ::
    -- ... -> Prompt (Map R Nat)@, the branch equality is @Map k v ~ a@
    -- with the given @a ~ Map R Nat@. The solver would fix @a := Map k
    -- v@. Thus, if the first solve fixes an outer meta variable, solve
    -- again. Each given that fixes an outer meta variable first rewrites
    -- the equality, here to @Map k v ~ Map R Nat@. That solve fixes only
    -- the meta variables of the branch. The given then proves the
    -- equality as written.
    solveKeepingOuterMetas cts = do
      branchGivens <- mapM (zonkPred . ctPred) (concatMap ctBranchGivens cts)
      if any isUnknownConstraint branchGivens
        then pure False
        else do
          predicates <- mapM (zonkPred . ctPred) cts
          enclosing <- filterM isOuterMeta (nubOrd (concatMap predMetaVars predicates))
          groupMetas <- concatMap collectMetaVars <$> mapM zonkType groupTypes
          outerMetas <- nubOrd . concatMap collectMetaVars <$> mapM (zonkType . TcMetaTv) (concatMap ctBranchOuterMetas cts <> enclosing <> groupMetas)
          let keepsOuterMetas = do
                solutions <- mapM (zonkType . TcMetaTv) outerMetas
                let bareMetas = [unique | TcMetaTv unique <- solutions]
                pure (length bareMetas == length outerMetas && length (nubOrd bareMetas) == length bareMetas)
              solved result = null (srResidual result) && null (inertDicts (srInerts result))
          attempt <- saveTcSnapshot
          result <- solveConstraints cts
          kept <- keepsOuterMetas
          if solved result && kept
            then pure True
            else do
              restoreTcSnapshot attempt
              rewritten <- concat <$> mapM (rewrittenByGivens (Set.fromList outerMetas)) cts
              if null rewritten
                then pure False
                else do
                  rewrittenResult <- solveConstraints rewritten
                  result' <- solveConstraints cts
                  kept' <- keepsOuterMetas
                  pure (solved rewrittenResult && solved result' && kept')
    -- An equality with each outer meta variable that a given of its
    -- branch fixes replaced by the type of that given. The new wanted has
    -- no givens and fresh evidence: it only fixes meta variables.
    rewrittenByGivens outerMetas ct = case ctPred ct of
      EqPred {} -> do
        givens <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
        let substitution =
              [ (unique, ty)
              | EqPred left right <- givens,
                (TcMetaTv unique, ty) <- [(left, right), (right, left)],
                Set.member unique outerMetas,
                unique `notElem` collectMetaVars ty
              ]
        if null substitution
          then pure []
          else do
            predicate <- zonkPred (ctPred ct)
            pure <$> newWanted (ctOrigin ct) (ctLoc ct) (substMetasPred substitution predicate)
      _ -> pure []

-- | The binders of a generalized local group. The bindings without a
-- signature that the monomorphism restriction does not restrict are
-- generalized together, over one shared set of type variables.
generalizedBinders :: GroupQuantification -> Map Entity TypeScheme -> Map Entity TcType -> LocalResiduals -> [UnqualifiedName] -> TcM [(UnqualifiedName, TcBinder)]
generalizedBinders quantification sigs placeholders residuals binders = do
  classified <- traverse classify binders
  schemes <- generalizeGroupAndCommit quantification (localResidualMonoMetas residuals) [(ty, preds) | Right (_, ty, preds) <- classified]
  depths <- sequence [binderDepths name preds | Right (name, _, preds) <- classified]
  pure (assemble classified (zipWith withPredDepths depths schemes))
  where
    -- A predicate of a nested context is deeper in the type of a binder by
    -- the number of the parameters of the binder (see 'schemePredDepths').
    binderDepths name preds
      | null (localResidualNested residuals) = pure []
      | otherwise = do
          key <- resolvedLocalTermKey name
          let arity = Map.findWithDefault 0 key (localResidualArities residuals)
          -- Equal predicates can have different depths. The smallest
          -- depth is the first context that an application reaches.
          pure
            [ if null found then 0 else arity + minimum found
            | predicate <- preds,
              let found = [depth | (known, depth) <- localResidualNested residuals, equalPred known predicate]
            ]
    classify name = do
      key <- resolvedLocalTermKey name
      case Map.lookup key sigs of
        Just scheme ->
          pure (Left (name, localSchemeBinder scheme))
        Nothing ->
          case Map.lookup key placeholders of
            Nothing -> do
              ty <- freshMetaTv
              pure (Left (name, TcMonoIdBinder ty))
            Just ty ->
              pure (Right (name, ty, MonoidMap.get key (localResidualPreds residuals)))
    assemble classified schemes =
      case (classified, schemes) of
        ([], _) -> []
        (Left fixed : rest, _) -> fixed : assemble rest schemes
        (Right (name, _, _) : rest, scheme : moreSchemes) -> (name, localSchemeBinder scheme) : assemble rest moreSchemes
        (Right (name, ty, _) : rest, []) -> (name, TcMonoIdBinder ty) : assemble rest []

-- | Residual constraints of a local binding group after the group solve.
data LocalResiduals = LocalResiduals
  { -- | Predicates that each generalized binder abstracts over.
    localResidualPreds :: MonoidMap Entity [Pred],
    -- | Constraints that the enclosing scope must solve.
    localResidualOuterCts :: [Ct],
    -- | Implications that the enclosing scope must solve.
    localResidualImplications :: [Implication],
    -- | Meta-variables that a retained constraint keeps monomorphic.
    --
    -- A constraint that the group cannot abstract over, such as an
    -- equality, is solved by the enclosing scope. Generalizing a
    -- meta-variable that such a constraint mentions would turn it into a
    -- skolem the enclosing scope can never fix, so the group leaves it
    -- alone; a later use of the binder settles it.
    localResidualMonoMetas :: [Unique],
    -- | The predicates of nested contexts that the binders abstract over,
    -- each with its nested depth (see 'ctNestedDepth').
    localResidualNested :: [(Pred, Int)],
    -- | The number of parameters of each function binder.
    localResidualArities :: Map Entity Int
  }

-- | The context that a partial signature gives its binder.
data ShapeContext = ShapeContext
  { -- | Whether the context has the extra-constraints wildcard.
    shapeExtraConstraints :: !Bool,
    -- | The predicates that the context writes.
    shapePreds :: ![Pred]
  }

-- | Split the residual constraints of a local binding group.
--
-- A constraint on a type variable that a function binder generalizes
-- becomes a parameter of that binder, as in GHC. Such a constraint is a
-- class constraint, a constraint whose head is a type family, such as
-- @1 <= n@, or an equality that waits on a type family application. The monomorphism
-- restriction keeps the constrained type variables of a pattern binding or
-- a zero-argument binding monomorphic, and its other type variables still
-- generalize. All other constraints go to the enclosing scope.
--
-- As in GHC, a partial signature without the extra-constraints wildcard only
-- lets its group abstract over the constraints that a written context gives.
-- Each other constraint goes to the enclosing scope too. The group still
-- quantifies the type variables of such a constraint. Thus the enclosing
-- scope cannot fix them, and it reports the constraint.
partitionLocalResiduals :: Map Entity ShapeContext -> Set.Set Entity -> Map Entity TcType -> [DeclGroup] -> [UnqualifiedName] -> SolveResult -> TcM LocalResiduals
partitionLocalResiduals shapeContexts binderSet placeholders groups binders solveResult = do
  isFamily <- isTypeFamilyTyCon
  -- The monomorphism restriction does not apply to a binder with a context
  -- in its signature, as in GHC. The extra-constraints wildcard is a context.
  let hasContext shape = shapeExtraConstraints shape || not (null (shapePreds shape))
  restrictedBinders' <- (`Set.difference` Map.keysSet (Map.filter hasContext shapeContexts)) <$> restrictedBinderKeys groups
  -- As in GHC, the group can abstract over a wanted that a pattern branch
  -- holds (see 'floatableWanteds'). A restricted group abstracts over no
  -- constraint, thus each wanted of its implications stays there.
  -- This step can give a meta variable a solution, thus it comes before the
  -- zonk of the other residuals.
  (leaving, implications) <-
    if Set.null restrictedBinders'
      then floatableWanteds (srImplications solveResult)
      else pure ([], srImplications solveResult)
  solvedResiduals <- mapM zonkCtPred (srResidual solveResult <> inertDicts (srInerts solveResult))
  -- A stuck equality that the group cannot abstract over can have a part
  -- that it can abstract over. The parts keep fewer meta-variables
  -- monomorphic (see 'splitStuckEquality').
  splitResiduals <- mapM zonkCtPred . concat =<< mapM (splitUnabstractable isFamily) solvedResiduals
  -- The monomorphism restriction applies to the type variables of the
  -- simplified constraints, as in GHC. The solver keeps a class wanted
  -- whole when it cannot solve all the context of its instance. With
  -- @instance C m => C (T i m)@, the wanted @C (T i0 m0)@ constrains only
  -- @m0@, thus a restricted binder still generalizes @i0@.
  simpleResidualCts <-
    if Set.null restrictedBinders'
      then pure splitResiduals
      else concat <$> mapM (simplifyByInstances reductionFuel) splitResiduals
  floated <- filter (canAbstract isFamily) <$> mapM zonkCtPred leaving
  let residualCts = simpleResidualCts <> floated
      floatedEvidence = map ctEvVar floated
      isFloated ct = ctEvVar ct `elem` floatedEvidence
  -- An implication that is not solved goes to the enclosing scope. As in
  -- GHC, the group does not quantify a meta variable that it mentions: the
  -- enclosing scope can still fix it.
  implicationMetas <- concatMap (predKindedMetaVars . ctPred) <$> mapM zonkCtPred (implicationResiduals (removeImplicationWanteds floatedEvidence implications))
  -- The enclosing scope also gets each constraint that mentions a skolem of
  -- a scope below the group (see 'partitionTrappedCts').
  trappedEvidence <- map ctEvVar . fst <$> partitionTrappedCts residualCts
  -- The meta-variables of an enclosing scope are fixed for this group.
  -- See 'TcLevel'.
  envMetaVars <- filterM isOuterMeta (nubOrd (concatMap (predKindedMetaVars . ctPred) residualCts))
  typeBinderInfos <- traverse (binderMetaInfo placeholders) binders
  arities <- concat <$> mapM groupArity groups
  -- The partial signatures that limit the constraints of the group.
  let limitingShapes = Map.filter (not . shapeExtraConstraints) shapeContexts
      groupContext = concatMap shapePreds (Map.elems shapeContexts)
  -- The binders that must not abstract over a constraint, for each
  -- constraint. A constraint that no context of the group gives has all
  -- binders.
  forbiddenOwners <-
    if Map.null limitingShapes
      then pure Map.empty
      else fmap Map.fromList . forM residualCts $ \ct -> do
        givenByGroup <- contextGives groupContext ct
        forbidden <-
          if givenByGroup
            then Set.fromList . map fst <$> filterM (\(_, shape) -> not <$> contextGives (shapePreds shape) ct) (Map.toList limitingShapes)
            else pure binderSet
        pure (ctEvVar ct, forbidden)
  -- Haskell 2010 rule 1 restricts a whole declaration group: when one
  -- binding of the group is a pattern binding or a binding without
  -- arguments and without a signature, no binder of the group abstracts
  -- over a constraint. The local bindings here are one dependency
  -- component, which is that group. In the @SqlSelect@ instance of
  -- @esqueleto@, @x = getType processRow@ and @processRow@ are one group,
  -- thus @processRow@ does not abstract over @SqlSelect b a@.
  let restricted
        | Set.null restrictedBinders' = restrictedBinders'
        | otherwise = Set.union restrictedBinders' (Set.fromList (map fst typeBinderInfos))
  -- A constraint the group cannot abstract over, such as an equality, is
  -- left to the enclosing scope. Its meta-variables must stay
  -- meta-variables: the enclosing scope solves the constraint by fixing
  -- them, which a quantified skolem would make impossible.
  let abstractable ct = canAbstract isFamily ct && ctEvVar ct `notElem` trappedEvidence
      monoMetaVars =
        Set.toList
          ( Set.fromList
              ( [ unique
                | ct <- residualCts,
                  not (abstractable ct),
                  unique <- predKindedMetaVars (ctPred ct),
                  unique `Set.notMember` envMetaSet
                ]
                  <> filter (`Set.notMember` envMetaSet) implicationMetas
              )
          )
      envMetaSet = Set.fromList envMetaVars
      fixedMetaSet = Set.fromList (envMetaVars ++ monoMetaVars)
      -- A kind argument of a predicate is a part of it too. In @SingKind
      -- ('KProxy :: KProxy k)@ only the kind @k@ is open, and the binder
      -- whose type has a variable of kind @k@ owns the predicate.
      generalizableMetas predicate = filter (`Set.notMember` fixedMetaSet) (predKindedMetaVars predicate)
      -- A binder also owns the type variables that a class constraint
      -- connects to its own type variables, as GHC grows the quantified
      -- variables. In @f v = composeFilter addHeader@ with @f :: () -> m
      -- ()@, the constraint @FilterMonad c m@ connects @c@ to @m@, so @f@
      -- also abstracts over @HasHeaders c@.
      classMetaSets = [generalizableMetas (ctPred ct) | ct <- residualCts, abstractable ct]
      growMetas metas =
        let grown = Set.unions (metas : [Set.fromList connected | connected <- classMetaSets, any (`Set.member` metas) connected])
         in if Set.size grown == Set.size metas then metas else growMetas grown
      binderInfos = [(key, Set.toList (growMetas (Set.fromList binderMetas))) | (key, binderMetas) <- typeBinderInfos]
      ownersOf metas = [key | (key, binderMetas) <- binderInfos, any (`elem` binderMetas) metas]
      classConstraintsOf cts = [(generalizable, ownersOf generalizable) | ct <- cts, abstractable ct, let generalizable = generalizableMetas (ctPred ct), not (null generalizable)]
      -- The restriction does not apply to a wanted of a nested context
      -- that the binding does not reach (see 'ctNestedDepth'). In GHC, the
      -- quantifier of that context stays in the type of the binding. With
      -- @via :: T -> forall a. C a => a -> Int@, the binding @eq = via@
      -- has the type @T -> forall a. C a => a -> Int@. Here, its scheme is
      -- @forall a. C a => T -> a -> Int@.
      --
      -- A type variable that an other constraint of a restricted binder
      -- constrains stays monomorphic. Thus a nested wanted that mentions
      -- such a variable is a constraint like the others.
      (nestedCts, plainCts) = List.partition (\ct -> ctNestedDepth ct > 0 && abstractable ct) residualCts
      settleNested plain candidates =
        let (_, constrained) = restrictedGroupOf (classConstraintsOf plain) restricted
            (free, held) = List.partition (not . any (`Set.member` constrained) . generalizableMetas . ctPred) candidates
         in if null held then (plain, free) else settleNested (plain <> held) free
      (constrainingCts, reachedCts) = settleNested plainCts nestedCts
      reachedEvidence = map ctEvVar reachedCts
      classConstraints = classConstraintsOf constrainingCts
      -- Haskell 2010 rule 1 keeps the constrained type variables of a
      -- restricted group monomorphic. A binder that shares such a variable
      -- belongs to the restricted group too, so its constraints also keep
      -- their variables monomorphic: in @f x = g (m * x)@ with @m =
      -- fromIntegral (h (f undefined))@, the result variable of @f@ stays
      -- open because @m@ constrains it. The unconstrained type variables of
      -- every binder still generalize.
      restrictedGroupOf constraints group =
        let constrained = Set.fromList (concat [metas | (metas, owners) <- constraints, any (`Set.member` group) owners])
            group' = Set.union restricted (Set.fromList (ownersOf (Set.toList constrained)))
         in if group' == group then (group, constrained) else restrictedGroupOf constraints group'
      (restrictedBinders, constrainedMetaVars) = restrictedGroupOf classConstraints restricted
      step (preds, outerCts, givens) ct =
        let predicate = ctPred ct
            generalizable = generalizableMetas predicate
            owners = ownersOf generalizable
         in if null generalizable || null owners || not (abstractable ct) || any (`Set.member` Map.findWithDefault Set.empty (ctEvVar ct) forbiddenOwners) owners || (any (`Set.member` restrictedBinders) owners && ctEvVar ct `notElem` reachedEvidence)
              then (preds, outerCts ++ [ct], givens)
              else (foldr (MonoidMap.adjust (addPredicate predicate)) preds owners, outerCts, givens ++ [ct])
      -- Each occurrence of a predicate gets evidence from the same given.
      -- Thus a binder abstracts over one dictionary for each distinct
      -- predicate, as a top-level binding does. Each use of the binder
      -- gives one wanted constraint for each predicate of its scheme. If
      -- equal predicates stay, the count increases at each level of a chain
      -- of local bindings.
      addPredicate predicate known
        | any (equalPred predicate) known = known
        | otherwise = known <> [predicate]
      (localPreds, outer, givenCts) = foldl step (MonoidMap.empty, [], []) residualCts
      -- Two equal predicates can have different kind arguments: one has the
      -- kind argument of the promoted @(:)@ and the other leaves it out. The
      -- evidence names the predicate that the binder abstracts over.
      abstracted predicate = fromMaybe predicate (List.find (equalPred predicate) (map ctPred givenCts))
  forM_ givenCts $ \ct ->
    bindEvidence (ctEvVar ct) $ case abstracted (ctPred ct) of
      predicate@EqPred {} -> EvCoercion (GivenCo predicate)
      predicate -> EvGiven predicate
  pure
    LocalResiduals
      { localResidualPreds = localPreds,
        -- A wanted of an implication that no binder abstracts over is not a
        -- simple wanted of the enclosing scope. It stays in its implication.
        localResidualOuterCts = filter (not . isFloated) outer,
        localResidualImplications = removeImplicationWanteds [ctEvVar ct | ct <- givenCts, isFloated ct] implications,
        localResidualMonoMetas = Set.toList (Set.fromList monoMetaVars <> constrainedMetaVars),
        localResidualNested = [(ctPred ct, ctNestedDepth ct) | ct <- givenCts, ctNestedDepth ct > 0, not (any (plainTwin ct) givenCts)],
        localResidualArities = Map.fromList arities
      }
  where
    -- Whether a written context proves a constraint. A proof that gives a
    -- meta-variable a type does not count: the binder quantifies it.
    contextGives context ct
      | null context = pure False
      | otherwise = do
          predicates <- mapM zonkPred context
          if any (equalPred (ctPred ct)) predicates
            then pure True
            else case ctPred ct of
              EqPred {} -> pure False
              predicate -> tcSpeculate $ do
                result <- solveDictWithGivens predicates ct
                after <- zonkPred predicate
                pure $ case result of
                  DictSolved -> equalPred after predicate
                  DictStuck _ -> False
    zonkCtPred ct = do
      predicate <- zonkPred (ctPred ct)
      pure (ct {ctPred = predicate})
    plainTwin ct other = ctNestedDepth other == 0 && equalPred (ctPred other) (ctPred ct)
    -- The number of parameters of a function binder.
    groupArity group =
      case group of
        MergedFunctionBind name _ (match : _) -> functionArity name match
        MergedFunctionBind {} -> pure []
        SingleDecl decl ->
          case peelDeclSourceSpan decl of
            DeclValue (FunctionBind name (match : _)) -> functionArity name match
            _ -> pure []
    functionArity name match = do
      key <- resolvedLocalTermKey name
      pure [(key, length (matchPats match))]
    -- A chain of instance contexts is short. The limit stops a chain
    -- that does not end.
    reductionFuel = 20 :: Int
    -- A given of the enclosing scope that can match the wanted after its
    -- meta variables get types solves the wanted later. As in GHC, an
    -- instance does not reduce such a wanted. In @f x = x < n where n =
    -- intVal p@ with the given @K a n@, the wanted @K a0 n@ waits for
    -- @a0 := a@. The instance @(S a, L a n) => K a n@ must not replace it
    -- with @S a0@ and @L a0 n@.
    simplifyByInstances fuel ct =
      case ctPred ct of
        ClassPred {} | fuel > 0, not (null (predKindedMetaVars (ctPred ct))) -> do
          -- The solver stopped this wanted at its depth limit. It stays whole,
          -- because its parts grow without end too.
          overflowed <- reductionOverflowed (ctPred ct)
          reduced <- if overflowed then pure Nothing else reduceByInstance WaitForGivens [] ct
          case reduced of
            Just parts -> concat <$> (mapM zonkCtPred parts >>= mapM (simplifyByInstances (fuel - 1)))
            Nothing -> pure [ct]
        _ -> pure [ct]
    splitUnabstractable isFamily ct =
      case ctPred ct of
        EqPred {} | not (canAbstract isFamily ct) -> splitStuckEquality ct
        _ -> pure [ct]
    -- Whether a binder can abstract over a constraint. Each other
    -- constraint goes to the enclosing scope.
    --
    -- An equality that keeps givens waits for them, not for a use of the
    -- binder. If the binder abstracts over it and has no use, a false
    -- equality gets no error.
    canAbstract isFamily ct =
      case ctPred ct of
        ClassPred {} -> True
        IrredPred {} -> True
        EqPred left right -> null (ctBranchGivens ct) && (quantifiableEquality isFamily left right || kindedFamilyEquality isFamily left right)
        _ -> False
    -- The kinds of the type variables of a binder are a part of its type.
    binderMetaInfo placeholderMap name = do
      key <- resolvedLocalTermKey name
      ty <- maybe (pure Nothing) (fmap Just . zonkType) (Map.lookup key placeholderMap)
      metas <- reachableKindMetas (maybe [] typeMetaVars ty)
      pure (key, metas)

-- | Whether an equality waits on a type family application that has a
-- meta-variable only in a kind argument, as @DemoteRep ('KProxy :: KProxy
-- k) ~ t MetaType@ in @propellor@. A use of the binder gives the kind, as
-- for 'quantifiableEquality'.
kindedFamilyEquality :: (TyCon -> Bool) -> TcType -> TcType -> Bool
kindedFamilyEquality isFamily left right = any familyOfMeta [left, right]
  where
    familyOfMeta ty =
      case ty of
        TcTyConApp tyCon kindArguments arguments -> isFamily tyCon && not (null (concatMap typeMetaVars (kindArguments <> arguments)))
        _ -> False

-- | The meta-variables of a predicate, with the meta-variables of its kind
-- arguments.
predKindedMetaVars :: Pred -> [Unique]
predKindedMetaVars = foldMapPredParts predKindedMetaVars typeMetaVars

-- | Free meta-variables of a zonked type.
typeMetaVars :: TcType -> [Unique]
typeMetaVars ty =
  case ty of
    TcMetaTv unique -> [unique]
    _ -> foldMapTypeParts predMetaVars typeMetaVars ty
