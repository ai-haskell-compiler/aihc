-- | Equality solver.
--
-- Handles unification of meta-variables, decomposition of type
-- constructor equalities, and building coercion evidence.
module Aihc.Tc.Solve.Equality
  ( solveEquality,
    residualEquality,
    solveSimpleEquality,
    solveGivenEquality,
    givenRewrites,
    rewriteByGivens,
    splitStuckEquality,
    EqResult (..),
  )
where

import Aihc.Tc.Constraint
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (kindedTyConAt, tcTypeKind, unifyKindsAt, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (applyGivenSubst)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality, predicateArgumentPairs)
import Aihc.Tc.Solve.Equality.Given (solveGivenEquality)
import Aihc.Tc.Solve.Equality.GivenRewrite (containsType, givenRewrites, rewriteByGivens, unfoldingRewrites)
import Aihc.Tc.Solve.Equality.Kind (alignFamilyKindArguments, alignProvedKinds, alignStuckKinds, keepKindArguments)
import Aihc.Tc.Solve.Equality.Simple (solveSimpleEquality)
import Aihc.Tc.Solve.Family
  ( isTypeFamilyApplication,
    isTypeFamilyTyCon,
    occursOutsideFamilies,
    reduceTypeFamilies,
    unsaturateFamilyApplication,
    waitsForReduction,
  )
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (replicateM, unless, zipWithM)
import Data.Map.Strict qualified as Map

-- | Result of attempting to solve an equality constraint.
data EqResult
  = -- | Solved: evidence bound.
    EqSolved
  | -- | Stuck: cannot solve yet (e.g. two different skolems).
    EqStuck !Ct
  | -- | Error: types are incompatible. The constraint is the part that
    -- fails, for the error message. Its evidence is not the evidence of the
    -- wanted, so a caller that keeps the wanted must keep the original.
    EqError !Ct
  deriving (Show)

-- | Attempt to solve an equality constraint.
solveEquality :: Ct -> TcM EqResult
solveEquality ct = do
  solved <- solveSimpleEquality ct
  if solved then pure EqSolved else solveGeneralEquality ct

-- | The part of a wanted equality that stays after an attempt to solve it.
-- An equality that fails stays whole, and a later attempt reports it.
residualEquality :: Ct -> TcM [Ct]
residualEquality ct = do
  result <- solveEquality ct
  pure $ case result of
    EqSolved -> []
    EqStuck stuck -> [stuck]
    EqError _ -> [ct]

-- | Solve an equality with all the rules of the solver.
solveGeneralEquality :: Ct -> TcM EqResult
solveGeneralEquality ct
  | null (ctBranchSkolems ct) || null (ctBranchOuterMetas ct) = solveEqualityInScope ct
  | otherwise = do
      -- A wanted that left a branch with a skolem must not give the skolem
      -- to a meta variable of the enclosing scope. The family application
      -- @Id t0@ of the wanted @Id t0 ~ a@ can reduce to a meta variable
      -- @n0@, which then must not become the existential @a@.
      result <- solveEqualityInScope ct
      case result of
        EqSolved -> do
          solutions <- mapM (zonkType . TcMetaTv) (ctBranchOuterMetas ct)
          let escapes = any (\solution -> any (`typeMentionsTyVar` solution) (ctBranchSkolems ct)) solutions
          pure (if escapes then EqError ct else EqSolved)
        _ -> pure result

solveEqualityInScope :: Ct -> TcM EqResult
solveEqualityInScope ct = do
  -- A wanted that left a scope with givens keeps them.
  branchGivens <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
  givens <- (<> branchGivens) <$> getGivenPredicates
  -- A given that is still an unknown constraint can rewrite the wanted
  -- when it gets its form. Thus the wanted waits for it, and does not fix
  -- a meta variable without it. The argument @trial v@ of @trial v \\
  -- apSingleHas@ has the given @c@ of @(\\) :: HasDict c e => (c => r) ->
  -- e -> r@, and the functional dependency of @HasDict@ fixes @c@ later.
  if any isUnknownConstraint branchGivens
    then pure (EqStuck ct)
    else
      if null givens
        then solveWithNoGivens ct
        else do
          proved <- solveGivenEquality givens ct
          if proved then pure EqSolved else solveRewrittenByGivens givens ct

-- | Solve a wanted equality in a scope with no given. The result is the
-- result of 'solveGivenEquality' and then 'solveWithoutGivens', but each
-- side is reduced only one time.
solveWithNoGivens :: Ct -> TcM EqResult
solveWithNoGivens ct = case ctPred ct of
  EqPred left right -> do
    left' <- zonkType left
    right' <- zonkType right
    if sameType left' right'
      then reflexive left' right' left' right'
      else do
        reducedLeft <- reduceTypeFamilies left'
        reducedRight <- reduceTypeFamilies right'
        if sameType reducedLeft reducedRight
          then reflexive left' right' reducedLeft reducedRight
          else solveEq (ct {ctPred = EqPred reducedLeft reducedRight}) reducedLeft reducedRight
  _ -> pure (EqStuck ct)
  where
    -- The same steps as a proof in 'solveGivenEquality'.
    reflexive left right provedLeft provedRight = do
      alignProvedKinds left right
      unless (sameObject left provedLeft && sameObject right provedRight) $
        alignProvedKinds provedLeft provedRight
      bindEvidence (ctEvVar ct) (EvCoercion (Refl (reflexiveWitness provedLeft provedRight)))
      pure EqSolved

-- | A wanted that still holds a meta variable cannot be proved from the
-- givens as it stands: with the given @texp ~ TExp a@, the wanted
-- @TExp t0 ~ texp@ is only provable once @t0@ is @a@. Rewriting the
-- wanted through the givens that fix a rigid variable gives
-- @TExp t0 ~ TExp a@, whose solution binds @t0@. The evidence for the
-- original wanted then comes from the givens, so the rewritten copy is
-- solved under an evidence variable that nothing reads.
--
-- The rewritten copy keeps the kind arguments of the wanted, because a type
-- variable has the kind that its binder gives, and a given does not change
-- that kind. The wanted @V \@d0 c0 x0 ~ V \@(k -> Type) c x@ gives @d0 := k
-- -> Type@, which is the kind that @x :: LoT (k -> Type)@ needs. Under the
-- given @k ~ Type@, a rewritten kind argument would give @d0 := Type ->
-- Type@. See 'keepKindArguments'.
solveRewrittenByGivens :: [Pred] -> Ct -> TcM EqResult
solveRewrittenByGivens givens ct = case ctPred ct of
  EqPred left right | not (null givens) -> do
    -- The givens are oriented in their reduced form, so the wanted is
    -- reduced too: with the given @Peano n ~ 'S k@, the wanted @Dim (L n)
    -- ~ 'S k0@ names @Peano n@ only after @Dim (L n)@ reduces.
    left' <- zonkType left >>= reduceTypeFamilies
    right' <- zonkType right >>= reduceTypeFamilies
    substitution <- givenRewrites givens
    -- One rewrite can make another rewrite apply. With the givens @t ~
    -- 'Request@, @m ~ m'@ and @TMessage m' ~ Req m'@, the wanted @Req t0 ~
    -- TMessage \@t m@ names the family application of the last given only
    -- after the first two rewrites. Thus the rewrites repeat until the
    -- type stays the same. The number of rounds has a limit, so a cycle
    -- of givens cannot stop the rewrite from ending. A rewrite whose
    -- result contains its source, as @ys ~ (Head ys ': Tail ys)@, applies
    -- again in each round and makes the type larger. Thus only the first
    -- round uses it.
    --
    -- A rewrite can also make a family application reducible, and the
    -- reduced form can then match a given. With the givens @Rep m ~ W rep@
    -- and @OpC rep ~ MemOp inner@, the wanted @OpC (Rep m) ~ MemOp t0@
    -- becomes @OpC (W rep)@, which reduces to @OpC rep@ only through the
    -- family instance. Thus each round reduces the families again.
    kindsStay <- and <$> mapM keepsKind [rule | rule@(from, _) <- substitution, containsType from left' || containsType from right']
    let keep written rewritten = if kindsStay then keepKindArguments (map fst substitution) written rewritten else rewritten
    rewrittenLeft <- keep left' <$> rewriteByGivens substitution left'
    rewrittenRight <- keep right' <$> rewriteByGivens substitution right'
    result <-
      if null substitution || (sameType rewrittenLeft left' && sameType rewrittenRight right')
        then solveWithoutGivens ct
        else solveCopy rewrittenLeft rewrittenRight
    -- The rewrites change @Body b P@ to @b@ for the given @b ~ Body b P@.
    -- The wanted @b ~ t0 P@ needs the opposite direction to bind @t0@ to
    -- @Body b@. Thus an unsolved wanted gets one more try, in which these
    -- givens replace each occurrence of their variable one time.
    let unfold = applyGivenSubst (unfoldingRewrites substitution)
        unfoldedLeft = unfold rewrittenLeft
        unfoldedRight = unfold rewrittenRight
    case result of
      EqSolved -> pure EqSolved
      _
        | sameType unfoldedLeft rewrittenLeft && sameType unfoldedRight rewrittenRight -> pure result
        | otherwise -> solveCopy unfoldedLeft unfoldedRight
  _ -> solveWithoutGivens ct
  where
    solveCopy left right = do
      scratch <- freshEvVar
      result <- solveWithoutGivens ct {ctPred = EqPred left right, ctEvVar = scratch}
      case result of
        EqSolved -> do
          proved <- solveGivenEquality givens ct
          pure (if proved then EqSolved else EqError ct)
        EqStuck _ -> pure (EqStuck ct)
        EqError _ -> pure (EqError ct)
    keepsKind (from, to) = sameType <$> (tcTypeKind from >>= zonkType) <*> (tcTypeKind to >>= zonkType)

solveWithoutGivens :: Ct -> TcM EqResult
solveWithoutGivens ct = case ctPred ct of
  EqPred t1 t2 -> do
    t1' <- zonkType t1 >>= reduceTypeFamilies
    t2' <- zonkType t2 >>= reduceTypeFamilies
    solveEq (ct {ctPred = EqPred t1' t2'}) t1' t2'
  _ -> pure (EqStuck ct)

-- | Solve an equality between two zonked and reduced types.
solveEq :: Ct -> TcType -> TcType -> TcM EqResult
solveEq ct rawLeft rawRight = do
  -- The extra arguments of a family application decompose like an
  -- application spine.
  t1 <- unsaturateFamilyApplication rawLeft
  t2 <- unsaturateFamilyApplication rawRight
  leftIsFamily <- isTypeFamilyApplication t1
  rightIsFamily <- isTypeFamilyApplication t2
  if (leftIsFamily || rightIsFamily) && not (isMetaTv t1) && not (isMetaTv t2)
    then do
      aligned <- alignFamilyKindArguments (ctLoc ct) t1 t2
      if aligned
        then do
          bindEvidence (ctEvVar ct) (EvCoercion (Refl t1))
          pure EqSolved
        else do
          kindsKnown <- alignStuckKinds (ctLoc ct) t1 t2
          if kindsKnown
            then solveWithoutGivens ct
            else -- A type family application that no equation reduces waits
            -- for its arguments to become known.
              pure (EqStuck ct)
    else solveEqShapes ct t1 t2

isMetaTv :: TcType -> Bool
isMetaTv ty =
  case ty of
    TcMetaTv _ -> True
    _ -> False

solveEqShapes :: Ct -> TcType -> TcType -> TcM EqResult
solveEqShapes ct t1 t2 = case (t1, t2) of
  -- Same meta: trivially solved.
  (TcMetaTv u1, TcMetaTv u2) | u1 == u2 -> do
    bindEvidence (ctEvVar ct) (EvCoercion (Refl t1))
    pure EqSolved
  -- Meta on left: solve by binding.
  (TcMetaTv u, _) -> solveTouchableEq ct u t2
  -- Meta on right: solve by binding.
  (_, TcMetaTv u) -> solveTouchableEq ct u t1
  -- Same rigid variable, whatever kinds its two occurrences carry.
  (TcTyVar v1, TcTyVar v2) | sameTyVar v1 v2 -> do
    bindEvidence (ctEvVar ct) (EvCoercion (Refl t1))
    pure EqSolved
  -- Two polymorphic types are equal up to the names of their bound
  -- variables.
  (TcForAllTy v1 b1, TcForAllTy v2 b2) ->
    do
      solveDecomposed ct t1 [(b1, applySubst (Map.singleton (tvUnique v2) (TcTyVar v1)) b2)]
  -- Two contexts are equal when their predicates are equal one by one.
  -- A predicate can still hold a meta variable that another part of the
  -- same equality binds, as the @t0@ of @(forall m. (m <= t0) => f m) ~
  -- (forall m. (m <= n) => f m)@ that the instantiation of @forall n.
  -- NatRepr n -> ...@ makes. Thus each pair of predicate arguments
  -- becomes an equality.
  (TcQualTy p1 b1, TcQualTy p2 b2)
    | length p1 == length p2,
      Just predicatePairs <- concat <$> sequence (zipWith predicateArgumentPairs p1 p2) ->
        solveDecomposed ct t1 (predicatePairs <> [(b1, b2)])
  _ -> do
    children <- decomposeNominalEquality t1 t2
    case children of
      Just pairs -> solveDecomposed ct witness pairs
      Nothing -> pure (EqError ct)
    where
      witness = reflexiveWitness t1 t2

-- | Solve a meta-variable equality by binding, if the meta variable is
-- touchable (see 'isUntouchableMeta'). When the other side is a touchable
-- meta variable, it gets the untouchable one. Else the equality waits.
solveTouchableEq :: Ct -> Unique -> TcType -> TcM EqResult
solveTouchableEq ct u ty = do
  untouchable <- isUntouchableMeta u
  waits <- waitsForReduction u ty
  if not untouchable
    then if waits then pure (EqStuck ct) else solveMetaEq ct u ty
    else case ty of
      TcMetaTv other -> do
        otherUntouchable <- isUntouchableMeta other
        if otherUntouchable then pure (EqStuck ct) else solveMetaEq ct other (TcMetaTv u)
      _ -> pure (EqStuck ct)

-- | Solve a meta-variable equality by binding.
solveMetaEq :: Ct -> Unique -> TcType -> TcM EqResult
solveMetaEq ct u ty
  | metaOccursIn u ty = do
      outside <- occursOutsideFamilies
      if outside u ty then pure (EqError ct) else breakFamilyCycle ct u ty
  -- A meta-variable stands for a monotype. Binding it to a polytype
  -- would let inference guess an impredicative instantiation. A type
  -- abstraction is not a polytype, and only it takes arguments (see
  -- 'typeAbstraction').
  | otherwise = do
      declaredKind <- readMetaTvKind u
      polytype <- if isPolyType ty then not . isAbstractionKind <$> zonkKind declaredKind else pure False
      if polytype
        then pure (EqError ct)
        else do
          -- A bare poly-kinded constructor keeps the kind of the meta, as in
          -- 'Aihc.Tc.Unify.unifyMetaTv'.
          solved <- kindedTyConAt declaredKind ty
          solvedKind <- tcTypeKind solved
          unifyKindsAt (ctLoc ct) declaredKind solvedKind
          writeMetaTv u solved
          bindEvidence (ctEvVar ct) (EvCoercion (Refl solved))
          pure EqSolved

-- | Solve @u ~ ty@ when the meta variable @u@ occurs in @ty@ only in the
-- arguments of type family applications.
--
-- Each family application that mentions @u@ changes to a fresh meta
-- variable, and @u@ gets the result as its solution. Then each fresh
-- variable must be equal to its application. For example, @m ~ ST
-- (PrimState m)@ gives @m := ST b@ and the equality @b ~ PrimState (ST
-- b)@. The application then reduces to @b@, and the equality holds.
--
-- When the solution itself is a family application, this procedure only
-- gives a new name to the same problem. The equality then waits, because a
-- family reduction can still remove the occurrence. This also stops the
-- procedure on its own equalities, which have a family application on one
-- side.
breakFamilyCycle :: Ct -> Unique -> TcType -> TcM EqResult
breakFamilyCycle ct u ty = do
  topFamily <- unsaturateFamilyApplication ty >>= isTypeFamilyApplication
  if topFamily
    then pure (EqStuck ct)
    else do
      (solution, breakers) <- replaceFamilyApplications u ty
      bound <- if metaOccursIn u solution then pure (EqStuck ct) else solveMetaEq ct u solution
      case bound of
        EqSolved -> do
          results <- mapM solveBreaker breakers
          pure $ case firstUnsolved results of
            Nothing -> EqSolved
            -- A family application that does not reduce yet keeps the
            -- original equality. Its retry decomposes to the same
            -- application, after the solution of @u@.
            Just EqStuck {} -> EqStuck ct
            Just result -> result
        _ -> pure bound
  where
    solveBreaker (breaker, application) = do
      evidence <- freshEvVar
      solveEquality (ct {ctPred = EqPred breaker application, ctEvVar = evidence})

-- | Replace each saturated type family application that mentions the meta
-- variable with a fresh meta variable of the same kind. The result gives
-- each fresh variable together with the application that it replaces.
replaceFamilyApplications :: Unique -> TcType -> TcM (TcType, [(TcType, TcType)])
replaceFamilyApplications u = go
  where
    go ty = case ty of
      TcKindedTyCon {} -> pure (ty, [])
      TcTyConApp tyCon kindArguments arguments -> do
        maybeInfo <- lookupTyConByIdentity tyCon
        case maybeInfo of
          Just info
            | tciFlavor info == TypeFamilyTyCon,
              length arguments >= tciArity info ->
                do
                  let (familyArguments, extraArguments) = splitAt (tciArity info) arguments
                      application = TcTyConApp tyCon kindArguments familyArguments
                  (application', applicationBreakers) <-
                    if metaOccursIn u application
                      then do
                        kind <- tcTypeKind application
                        breaker <- freshMetaTvOfKind kind
                        pure (breaker, [(breaker, application)])
                      else pure (application, [])
                  (extraArguments', extraBreakers) <- goList extraArguments
                  pure (foldl mkAppTy application' extraArguments', applicationBreakers <> extraBreakers)
          _ -> do
            (arguments', breakers) <- goList arguments
            pure (TcTyConApp tyCon kindArguments arguments', breakers)
      TcFunTy argument result -> do
        (argument', argumentBreakers) <- go argument
        (result', resultBreakers) <- go result
        pure (TcFunTy argument' result', argumentBreakers <> resultBreakers)
      TcAppTy function argument -> do
        (function', functionBreakers) <- go function
        (argument', argumentBreakers) <- go argument
        pure (mkAppTy function' argument', functionBreakers <> argumentBreakers)
      _ -> pure (ty, [])
    goList arguments = do
      results <- mapM go arguments
      pure (map fst results, concatMap snd results)

solveDecomposed :: Ct -> TcType -> [(TcType, TcType)] -> TcM EqResult
solveDecomposed ct witness pairs = do
  results <- mapM solvePair pairs
  case firstUnsolved results of
    Nothing -> do
      -- A wanted that left a scope with givens keeps them, and they can
      -- be what proves it.
      branchGivens <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
      givens <- (<> branchGivens) <$> getGivenPredicates
      proved <- solveGivenEquality givens ct
      unless proved (bindEvidence (ctEvVar ct) (EvCoercion (Refl witness)))
      pure EqSolved
    Just EqStuck {} -> pure (EqStuck ct)
    Just result -> pure result
  where
    solvePair (left, right) = do
      evidence <- freshEvVar
      solveEquality (ct {ctPred = EqPred left right, ctEvVar = evidence})

-- | Split a stuck equality into the equalities of its parts, as GHC keeps
-- them.
--
-- The solver keeps a whole equality when one of its parts is stuck. A
-- local binding group cannot abstract over the equality @m [Q] ~ m (Con
-- a)@, thus it keeps @m@ and @a@ monomorphic. The part @[Q] ~ Con a@ waits
-- on a type family, and the group can abstract over it. Then a sibling
-- with a signature does not capture @m@. Agda has this form in
-- @Agda.Syntax.Translation.AbstractToConcrete@.
--
-- The result gives the parts that are not solved. The evidence of the
-- equality comes from the evidence of its parts. Only a type constructor
-- application, a function type, or a type application is split, because
-- its congruence coercion has the same form as the type.
splitStuckEquality :: Ct -> TcM [Ct]
splitStuckEquality ct = case ctPred ct of
  EqPred rawLeft rawRight -> do
    left <- zonkType rawLeft >>= reduceTypeFamilies
    right <- zonkType rawRight >>= reduceTypeFamilies
    isFamily <- isTypeFamilyTyCon
    case congruence isFamily left right of
      Nothing -> pure [ct]
      Just (pairs, coercion) -> do
        evidences <- replicateM (length pairs) freshEvVar
        results <- zipWithM solvePart pairs evidences
        bindEvidence (ctEvVar ct) (EvCoercion (coercion (map CoVar evidences)))
        concat <$> mapM remaining results
  _ -> pure [ct]
  where
    solvePart (left, right) evidence = do
      let part = ct {ctPred = EqPred left right, ctEvVar = evidence}
      (part,) <$> solveEquality part
    remaining (part, result) = case result of
      EqSolved -> pure []
      EqStuck stuck -> splitStuckEquality stuck
      EqError _ -> pure [part]
    congruence isFamily left right = case (left, right) of
      (TcTyConApp leftCon leftKinds leftArgs, TcTyConApp rightCon rightKinds rightArgs)
        | leftCon == rightCon,
          not (isFamily leftCon),
          not (null leftArgs),
          length leftArgs == length rightArgs ->
            let kindPairs = pairedKindArguments leftKinds rightKinds
                build coercions =
                  let (kindCoercions, argCoercions) = splitAt (length kindPairs) coercions
                   in TyConAppCo leftCon leftArgs argCoercions kindCoercions
             in Just (kindPairs <> zip leftArgs rightArgs, build)
      (TcFunTy leftArg leftResult, TcFunTy rightArg rightResult) ->
        Just ([(leftArg, rightArg), (leftResult, rightResult)], binary FunCo left)
      (TcAppTy leftFunction leftArg, TcAppTy rightFunction rightArg) ->
        Just ([(leftFunction, rightFunction), (leftArg, rightArg)], binary AppCo left)
      _ -> Nothing
    -- Each congruence gets one proof for each of its two parts.
    binary congruenceCo _ [first, second] = congruenceCo first second
    binary _ ty _ = Refl ty

firstUnsolved :: [EqResult] -> Maybe EqResult
firstUnsolved [] = Nothing
firstUnsolved (EqSolved : rest) = firstUnsolved rest
firstUnsolved (result : _) = Just result
