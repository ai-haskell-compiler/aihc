-- | Equality solver.
--
-- Handles unification of meta-variables, decomposition of type
-- constructor equalities, and building coercion evidence.
module Aihc.Tc.Solve.Equality
  ( solveEquality,
    solveSimpleEquality,
    solveGivenEquality,
    givenRewrites,
    rewriteByGivens,
    splitStuckEquality,
    EqResult (..),
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (kindedTyConAt, predicateKindsMentionMeta, tcTypeKind, unifyKindsAt, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (allGivenEqualities, distinctBy, applyGivenSubst, applyGivenSubstKeeping, applyPreparedSubst, cycleBreakers, prepareGivenSubst, preparedSource, proveFromEqualities)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality, predicateArgumentPairs)
import Aihc.Tc.Solve.Family (isFamilyHeadedApplication, isTypeFamilyApplication, isTypeFamilyTyCon, occursOutsideFamilies, reduceTypeFamilies, tyVarOccursOutsideFamilies, unsaturateFamilyApplication, waitsForReduction)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (replicateM, unless, when, zipWithM, zipWithM_)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set

-- | Preserve a proof from the current signature or pattern scope.
solveGivenEquality :: [Pred] -> Ct -> TcM Bool
solveGivenEquality givens ct = case ctPred ct of
  EqPred left right -> do
    left' <- zonkType left
    right' <- zonkType right
    -- A given can name a family application that the wanted has reduced:
    -- the given @AllB c b ~ GAll 0 c (GAllRepB b)@ against the wanted
    -- @AllB c b ~ GAll 0 c (TagSelf0' ...)@. Compare both in the reduced
    -- form. Each proof still names its given as written, and the System FC
    -- lint compares the types up to the same reductions.
    --
    -- Two equal types need no given. This is the frequent case, and the
    -- given equalities need no computation then. With no given, only
    -- reflexivity proves the wanted.
    result <-
      if sameType left' right'
        then pure (Just (Refl (reflexiveWitness left' right'), left', right'))
        else
          if null givens
            then do
              reducedLeft <- reduceTypeFamilies left'
              reducedRight <- reduceTypeFamilies right'
              pure $
                if sameType reducedLeft reducedRight
                  then Just (Refl (reflexiveWitness reducedLeft reducedRight), reducedLeft, reducedRight)
                  else Nothing
            else do
              equalities <- mapM zonkPred givens >>= allGivenEqualities
              asWritten <- proveFromEqualities equalities left' right'
              case asWritten of
                Just proof -> pure (Just (proof, left', right'))
                Nothing -> do
                  reduced <- traverse (\(givenLeft, givenRight, proof) -> (,,proof) <$> reduceTypeFamilies givenLeft <*> reduceTypeFamilies givenRight) equalities
                  reducedLeft <- reduceTypeFamilies left'
                  reducedRight <- reduceTypeFamilies right'
                  fmap (,reducedLeft,reducedRight) <$> proveFromEqualities reduced reducedLeft reducedRight
    case result of
      Just (proof, provedLeft, provedRight) -> do
        alignProvedKinds left' right'
        -- A reduction can give a fresh kind meta-variable for a result
        -- kind of the family (see 'reduceTypeFamilies'). The proof
        -- compares the reduced sides up to their kinds, so align them too:
        -- @Same NP@ reduces to @NP \@k@, and the proof of @NP \@k ~ NP
        -- \@k1@ must make @k@ be @k1@.
        unless (sameObject left' provedLeft && sameObject right' provedRight) $
          alignProvedKinds provedLeft provedRight
        bindEvidence (ctEvVar ct) (EvCoercion proof)
        pure True
      Nothing -> pure False
  _ -> pure False

-- | Unify the open kinds of two types that a given proves equal.
--
-- The proof compares types up to their kinds. The kind arguments of a
-- poly-kinded type constructor are not visible arguments, thus a proof of
-- @Shape '[] ~ Shape xs@ from the given @xs ~ '[]@ does not relate the
-- kinds. Two equal types have one kind, as in GHC, where the decomposition
-- of @Shape \@k1 '[] ~ Shape \@k xs@ also gives @k1 ~ k@. Without this
-- step, the kind @k1@ of a use of the constructor @ShapeNil@ stays open.
--
-- Only a kind with a meta-variable is unified. A rigid kind can differ, as
-- in a heterogeneous given @a :~~: b@.
alignProvedKinds :: TcType -> TcType -> TcM ()
alignProvedKinds left right
  -- One object has the same kinds as itself.
  | sameObject left right = pure ()
  | typeMentionsMeta left || typeMentionsMeta right = go left right
  | otherwise = pure ()
  where
    go leftType rightType | sameObject leftType rightType = pure ()
    go leftType@(TcTyConApp leftCon leftKinds leftArgs) rightType@(TcTyConApp rightCon rightKinds rightArgs)
      | leftCon == rightCon,
        isKindedTyCon leftType == isKindedTyCon rightType,
        length leftArgs == length rightArgs = do
          -- A type family is not injective. Two applications of a family
          -- with different arguments can be equal because the two reduce
          -- to one type: @Apply (K f g) x@ and @Apply f (Apply g x)@. The
          -- arguments at one position are then not equal types, and their
          -- kinds can differ. Only the two applications have one kind.
          -- The arguments after the family arity are the arguments of an
          -- application spine, and they are related.
          arity <- familyArity leftCon
          case arity of
            Just count
              | not (and (zipWith sameType (take count leftArgs) (take count rightArgs))) -> do
                  alignLeaves (TcTyConApp leftCon leftKinds (take count leftArgs)) (TcTyConApp rightCon rightKinds (take count rightArgs))
                  zipWithM_ go (drop count leftArgs) (drop count rightArgs)
            _ -> do
              mapM_ (uncurry unifyOpen) (pairedKindArguments leftKinds rightKinds)
              zipWithM_ go leftArgs rightArgs
    go (TcFunTy leftArg leftResult) (TcFunTy rightArg rightResult) =
      go leftArg rightArg >> go leftResult rightResult
    -- A partial application keeps the kind arguments of its constructor:
    -- @Const \@k a@ in @All (Const a)@.
    go (TcAppTy leftFunction leftArg) (TcAppTy rightFunction rightArg) =
      go leftFunction rightFunction >> go leftArg rightArg
    go leftLeaf rightLeaf = alignLeaves leftLeaf rightLeaf
    alignLeaves leftLeaf rightLeaf
      | sameType leftLeaf rightLeaf = pure ()
      | otherwise = do
          leftKind <- tcTypeKind leftLeaf >>= zonkType
          rightKind <- tcTypeKind rightLeaf >>= zonkType
          unifyOpen leftKind rightKind
    -- The arity of a type family. A different type constructor gives
    -- 'Nothing'.
    familyArity tyCon = do
      maybeInfo <- lookupTypeFamilyByIdentity tyCon
      pure $ case maybeInfo of
        Just info | tciFlavor info == TypeFamilyTyCon -> Just (tciArity info)
        _ -> Nothing
    unifyOpen leftKind rightKind = unless (sameObject leftKind rightKind) $ do
      leftKind' <- zonkType leftKind
      rightKind' <- zonkType rightKind
      unless (sameType leftKind' rightKind' || not (typeMentionsMeta leftKind' || typeMentionsMeta rightKind')) $
        unifyKindsAt Nothing leftKind' rightKind'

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

-- | Solve an equality that needs only structural unification, and tell
-- whether it was one. Most equalities of a module are of this form, for
-- example @t0 ~ Int@ and @t0 -> t1 ~ Int -> Bool@.
--
-- The scope must have no given equality, and the wanted must not come from
-- a pattern branch. Then 'solveGeneralEquality' gives the same solutions in
-- the same order, but it zonks and reduces each part of the equality
-- again. When the walk meets a part that is not simple, the general solver
-- does the full equality again. The solutions that the walk found before
-- that part are also the first solutions of the general solver.
solveSimpleEquality :: Ct -> TcM Bool
solveSimpleEquality ct = case ctPred ct of
  EqPred left right
    | null (ctBranchGivens ct),
      null (ctBranchSkolems ct) || null (ctBranchOuterMetas ct) -> do
        -- A given that is an open constraint variable can have an equality
        -- as its solution.
        --
        -- The solver keeps the equalities of the givens only when no kind
        -- in the givens is open. Without this test, each wanted of a match
        -- on a GADT collected the equalities of its givens again.
        givens <- getGivenPredicates >>= mapM zonkPred
        plain <-
          if any isEquality givens || any predicateKindsMentionMeta givens
            then pure False
            else null <$> allGivenEqualities givens
        solved <- if plain then unifySimple (ctLoc ct) left right else pure False
        when solved $
          bindEvidence (ctEvVar ct) (EvCoercion (Refl (reflexiveWitness left right)))
        pure solved
  _ -> pure False
  where
    isEquality predicate = case predicate of
      EqPred {} -> True
      _ -> False

-- | Unify two types that have no type family application, no quantifier,
-- and no open kind at the places that the walk visits. The result is
-- 'False' at the first part that is different.
unifySimple :: Maybe SourceSpan -> TcType -> TcType -> TcM Bool
unifySimple loc = go
  where
    go left right
      | sameObject left right = pure True
      | otherwise = case (left, right) of
          (TcMetaTv leftMeta, TcMetaTv rightMeta)
            | leftMeta == rightMeta -> pure True
          (TcMetaTv meta, _) -> do
            solution <- readMetaTv meta
            case solution of
              Just solved -> go solved right
              Nothing -> goOpen meta right
          (_, TcMetaTv meta) -> do
            solution <- readMetaTv meta
            case solution of
              Just solved -> go left solved
              Nothing -> solve meta left
          (TcTyConApp leftCon leftKinds leftArgs, TcTyConApp rightCon rightKinds rightArgs)
            | leftCon == rightCon,
              sameLength leftArgs rightArgs,
              sameClosedKinds leftKinds rightKinds -> do
                isFamily <- isTypeFamilyTyCon
                if isFamily leftCon then pure False else goAll leftArgs rightArgs
          (TcFunTy leftArg leftResult, TcFunTy rightArg rightResult) -> do
            solved <- go leftArg rightArg
            if solved then go leftResult rightResult else pure False
          (TcTyVar leftVar, TcTyVar rightVar) ->
            pure (sameTyVar leftVar rightVar && not (typeMentionsMeta left) && not (typeMentionsMeta right))
          (TcArrowTy, TcArrowTy) -> pure True
          (TcTyLit leftLit, TcTyLit rightLit) -> pure (leftLit == rightLit)
          _ -> pure False
    -- The left side is a meta variable with no solution.
    goOpen meta right = case right of
      TcMetaTv other -> do
        solution <- readMetaTv other
        case solution of
          Just solved -> go (TcMetaTv meta) solved
          Nothing -> do
            untouchable <- isUntouchableMeta meta
            if untouchable then solve other (TcMetaTv meta) else solve meta right
      _ -> solve meta right
    goAll (left : leftRest) (right : rightRest) = do
      solved <- go left right
      if solved then goAll leftRest rightRest else pure False
    goAll _ _ = pure True
    -- The steps of 'solveMetaEq' for a type without a type family
    -- application and without a quantifier.
    solve meta ty = do
      untouchable <- isUntouchableMeta meta
      if untouchable
        then pure False
        else do
          zonked <- zonkType ty
          isFamily <- isTypeFamilyTyCon
          if isSimpleSolution isFamily meta zonked
            then do
              declaredKind <- readMetaTvKind meta
              solved <- kindedTyConAt declaredKind zonked
              solvedKind <- tcTypeKind solved
              unifyKindsAt loc declaredKind solvedKind
              writeMetaTv meta solved
              pure True
            else pure False
    sameLength (_ : leftRest) (_ : rightRest) = sameLength leftRest rightRest
    sameLength [] [] = True
    sameLength _ _ = False
    sameClosedKinds [] [] = True
    sameClosedKinds (left : leftRest) (right : rightRest) =
      sameType left right && not (typeMentionsMeta left) && not (typeMentionsMeta right) && sameClosedKinds leftRest rightRest
    sameClosedKinds _ _ = False

-- | Whether a zonked type can be the solution of the meta variable without
-- more tests: the variable does not occur in it, and it has no type family
-- application and no quantifier.
isSimpleSolution :: (TyCon -> Bool) -> Unique -> TcType -> Bool
isSimpleSolution isFamily meta = go
  where
    go ty = case ty of
      TcMetaTv other -> other /= meta
      TcTyVar _ -> True
      TcTyLit _ -> True
      TcArrowTy -> True
      TcTyConApp tyCon kindArguments arguments -> not (isFamily tyCon) && goAll kindArguments && goAll arguments
      TcFunTy argument result -> go argument && go result
      TcAppTy function argument -> go function && go argument
      TcForAllTy {} -> False
      TcQualTy {} -> False
    goAll types = case types of
      [] -> True
      ty : rest -> go ty && goAll rest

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

-- | Give the parts of a rewritten type the kind arguments of the written
-- type. A part that one of the given source types replaces stays as it is.
--
-- This is correct only if each rewrite gives a type with the same kind.
-- With the given @a ~~ b@ for @a :: k@ and @b :: j@, the type @T \@k a@
-- becomes @T \@j b@.
keepKindArguments :: [TcType] -> TcType -> TcType -> TcType
keepKindArguments sources = go
  where
    go written rewritten
      | any (equalType written) sources = rewritten
      | otherwise = case (written, rewritten) of
          (TcTyConApp tyCon kindArguments arguments, TcTyConApp tyCon' kindArguments' arguments')
            | tyCon == tyCon',
              length kindArguments == length kindArguments',
              length arguments == length arguments' ->
                TcTyConApp tyCon' kindArguments (zipWith go arguments arguments')
          (TcFunTy argument result, TcFunTy argument' result') -> TcFunTy (go argument argument') (go result result')
          (TcAppTy function argument, TcAppTy function' argument') -> TcAppTy (go function function') (go argument argument')
          _ -> rewritten

-- | Apply the rewrites of 'givenRewrites' to a type, and reduce its
-- families. The rewrites repeat while the type changes. See
-- 'solveRewrittenByGivens' for the reasons.
rewriteByGivens :: [(TcType, TcType)] -> TcType -> TcM TcType
rewriteByGivens substitution ty = do
  -- The solver also rewrites each part of a wanted. Thus the first round must
  -- not rewrite the result of an earlier rewrite again.
  kept <- concat <$> mapM (uncurry cycleBreakers) cyclic
  reduced <- reduceTypeFamilies (applyGivenSubstKeeping kept folding ty)
  rewriteRounds (length repeatable) repeatable reduced
  where
    cyclic = filter (uncurry containsType) folding
    folding = filter (`notElem` unfoldingRewrites substitution) substitution
    repeatable = filter (\(source, result) -> not (containsType source result)) substitution

-- | The rewrites from a variable to a family application that contains it,
-- when the opposite rewrite is also there. The given @b ~ Body b P@ gives
-- such a pair (see 'rewritesOfGivens'). The normal rewrite of a type uses
-- only the opposite rewrite.
unfoldingRewrites :: [(TcType, TcType)] -> [(TcType, TcType)]
unfoldingRewrites substitution =
  [ (source, result)
  | (source, result) <- substitution,
    containsType source result,
    (result, source) `elem` substitution
  ]

-- | Apply the given rewrites and reduce the families again while the type
-- changes, at most the given number of extra rounds.
rewriteRounds :: Int -> [(TcType, TcType)] -> TcType -> TcM TcType
rewriteRounds rounds substitution ty = do
  rewritten <- reduceTypeFamilies (applyGivenSubst substitution ty)
  if rounds <= 0 || sameType rewritten ty
    then pure rewritten
    else rewriteRounds (rounds - 1) substitution rewritten

-- | True when the type is the second type or a part of it.
containsType :: TcType -> TcType -> Bool
containsType part = go
  where
    go ty
      | ty == part = True
      | otherwise = case ty of
          TcTyConApp _ kindArgs args -> any go kindArgs || any go args
          TcFunTy a b -> go a || go b
          TcAppTy f a -> go f || go a
          TcForAllTy _ body -> go body
          TcQualTy _ body -> go body
          _ -> False

-- | The rewrites that the given equalities allow, each from a type to the
-- type that replaces it.
givenRewrites :: [Pred] -> TcM [(TcType, TcType)]
givenRewrites givens = do
  zonked <- mapM zonkPred givens
  if any predicateMentionsMeta zonked
    then rewritesOfGivens givens
    else do
      known <- lookupGivenRewrites zonked
      case known of
        Just rewrites -> pure rewrites
        Nothing -> do
          rewrites <- rewritesOfGivens givens
          recordGivenRewrites zonked rewrites
          pure rewrites

-- | The rewrites of 'givenRewrites', without the cache.
rewritesOfGivens :: [Pred] -> TcM [(TcType, TcType)]
rewritesOfGivens givens = do
  equalities <- allGivenEqualities givens
  -- A given is oriented in its reduced form. The given @bool ~ BooleanOf
  -- (z -> a)@ reduces to @bool ~ (z -> BooleanOf a)@. As written it only
  -- rewrites the family application, but the wanted @(z -> t0) ~ bool@
  -- needs the rewrite of @bool@ to bind @t0@.
  -- A side can be a meta variable with a solution. The rewrite of an
  -- untouchable meta variable needs the zonked side (see 'orient').
  reduced <- traverse (\(left, right, proof) -> (,,proof) <$> (zonkType left >>= reduceTypeFamilies) <*> (zonkType right >>= reduceTypeFamilies)) equalities
  outside <- tyVarOccursOutsideFamilies
  parts <- distinctParts . concat <$> mapM (\(left, right, _) -> decompose left right) reduced
  -- Two givens with the same family application make its other sides
  -- equal, as in GHC. The given @h ~ GF (p s)@ of a class method and the
  -- given @GF (p s) ~ f s@ of its instance both orient to a rewrite of
  -- @GF (p s)@. Thus no rewrite applies to @h@, and the wanted @h ~ t0 s@
  -- stays stuck. The part @h ~ f s@ rewrites @h@ and binds @t0@ to @f@.
  familySides <- concat <$> mapM familySide parts
  let sidesByFamily = Map.fromListWith (flip (<>)) [(family, [(number, family, side)]) | (number, (family, side)) <- zip [0 :: Int ..] familySides]
  shared <-
    concat
      <$> sequence
        [ decompose first second
        | (number, (family, first)) <- zip [0 ..] familySides,
          (number', family', second) <- Map.findWithDefault [] family sidesByFamily,
          number' > number,
          sameType family family',
          not (sameType first second)
        ]
  saturated <- saturate givenSaturationRounds (distinctParts (parts <> shared))
  rewrites <- map withoutProof . distinctParts . map withProof . concat <$> mapM (orient outside) saturated
  pure (rewriteSources givenSaturationRounds rewrites rewrites)
  where
    -- A rewrite whose source has the arguments that the other rewrites
    -- give, as in GHC. With the givens @Anno (S (Anno b)) ~ A@ and @Anno b
    -- ~ B@, the second rewrite can change a type to @Anno (S B)@ before the
    -- first rewrite applies. A substitution applies each rewrite one time,
    -- from the last one to the first one. Thus these rewrites come first.
    -- A given can contain the application of a second given, which contains
    -- the application of a third given. Thus each round uses the rewrites
    -- of the previous rounds.
    rewriteSources rounds written known
      | rounds <= (0 :: Int) || null new = known
      | otherwise = rewriteSources (rounds - 1) written (new <> known)
      where
        knownKeys = Set.fromList (map (partKey . withProof) known)
        new =
          [ rewrite
          | rewrite <- mapMaybe (rewriteArguments (prepareGivenSubst known)) written,
            Set.notMember (partKey (withProof rewrite)) knownKeys
          ]
    rewriteArguments prepared (source, result) = case source of
      TcTyConApp tyCon kindArguments arguments@(_ : _)
        | arguments' <- map (applyPreparedSubst prepared) arguments,
          source' <- TcTyConApp tyCon kindArguments arguments',
          not (sameType source source'),
          not (sameType source' result) ->
            Just (source', result)
      _ -> Nothing
    withProof (left, right) = (left, right, ())
    withoutProof (left, right, ()) = (left, right)
    -- The parts without a repeat. The superclasses of many givens give
    -- the same family application, and each two of its sides give a part.
    -- In @ClosestPairDist@ of @aern2-real@, 506 equalities gave 12,849
    -- parts, and 896 of them were different. Each round of 'saturate'
    -- rewrites each part with each rewrite.
    distinctParts = distinctBy partKey
    partKey (left, right, ()) = (KindedShape left, KindedShape right)
    -- A given can fix a variable that a family argument of another given
    -- names. Two nested GADT matches give @b ~ RingBase r@ and then @r ~
    -- 'BoolRing@. As written, the first given only rewrites @RingBase r@
    -- to @b@. The second given rewrites it to @b ~ RingBase 'BoolRing@,
    -- which reduces to @b ~ 'BoolBase@, and that rewrites @b@ in the wanted
    -- @Abstract b ~ Flag@. Thus the givens that fix a variable rewrite the
    -- other givens, as in GHC. The original givens stay, and each round
    -- adds only the new parts.
    saturate :: Int -> [(TcType, TcType, ())] -> TcM [(TcType, TcType, ())]
    saturate rounds current
      | rounds <= 0 = pure current
      | otherwise = do
          let fixed =
                [ tyVar
                | (left, right, _) <- current,
                  (TcTyVar tyVar, other) <- [(left, right), (right, left)],
                  not (isRigidVariable other)
                ]
          rewrites <- concat <$> mapM (variableRewrite fixed) current
          familyRewrites <- concat <$> mapM familyRewrite current
          if null rewrites && null familyRewrites
            then pure current
            else do
              let substitute = applyGivenSubst rewrites
                  changed =
                    [ (left', right')
                    | (left, right, _) <- current,
                      let left' = substitute left
                          right' = substitute right,
                      not (sameType left' left && sameType right' right)
                    ]
              reducedChanged <- traverse (\(left, right) -> (,) <$> reduceTypeFamilies left <*> reduceTypeFamilies right) changed
              unblocked <- concat <$> mapM (unblockedBy (prepareGivenSubst familyRewrites)) current
              newParts <- concat <$> mapM (uncurry decompose) (reducedChanged <> unblocked)
              let known (left, right, _) = any (\(left', right', _) -> sameType left left' && sameType right right') current
                  currentKeys = Set.fromList (map partKey current)
                  additions = [part | part@(left, right, _) <- distinctParts newParts, not (sameType left right), Set.notMember (partKey part) currentKeys, not (known part)]
              if null additions then pure current else saturate (rounds - 1) (current <> additions)
    -- A given can give a type to a family application that is an argument
    -- of a family application of another given. The second application
    -- can then reduce, as in GHC. In @instance (Rep s ~ SOP '[xs], RepNP s
    -- ~ rep) => GenericNP s rep@ of @tuple-sop@, the second given reduces
    -- to @ToNP (Rep s) ~ rep@. The first given changes it to @ToNP (SOP
    -- '[xs]) ~ rep@, which reduces to @NP xs ~ rep@, and that rewrites
    -- @rep@ in the wanted @rep ~ NP t0@. Only a given that reduces after
    -- the rewrite gives a new part, and only when the new part fixes a
    -- rigid variable. A new rewrite of a family application would replace
    -- the written application in the solution of a meta variable.
    familyRewrite (left, right, _) = do
      leftIsFamily <- isTypeFamilyApplication left
      rightIsFamily <- isTypeFamilyApplication right
      pure $ case (leftIsFamily, rightIsFamily) of
        (True, False) | not (containsType left right) -> [(left, right)]
        (False, True) | not (containsType right left) -> [(right, left)]
        _ -> []
    unblockedBy familyRewrites (left, right, _) = do
      let -- A given does not rewrite its own family application.
          others = [rewrite | rewrite <- familyRewrites, let source = preparedSource rewrite, not (sameType source left), not (sameType source right)]
          left' = applyPreparedSubst others left
          right' = applyPreparedSubst others right
      if null others || (sameType left' left && sameType right' right)
        then pure []
        else do
          reducedLeft <- reduceTypeFamilies left'
          reducedRight <- reduceTypeFamilies right'
          pure
            [ (reducedLeft, reducedRight)
            | not (sameType reducedLeft left' && sameType reducedRight right'),
              isRigidVariable reducedLeft || isRigidVariable reducedRight
            ]
    -- A rewrite of a rigid variable to a type that is not a family
    -- application. The type must not name a variable that a given fixes.
    -- The givens @s ~ G st@ and @st ~ Set ds l s@ make a cycle. If a
    -- rewrite names a fixed variable, each round unrolls the cycle again.
    --
    -- A rewrite of a variable to a variable does not make a type larger,
    -- so a fixed variable can be its result. It has the direction of
    -- 'orient'. The method given @PI (Fixed p s) ~ s'@ reduces to @s ~
    -- s'@, and the instance given @s ~ PI (p s)@ fixes both @s@ and @s'@.
    -- The rewrite of @s@ changes the given @GF (p s) ~ f s@ to @GF (p s')
    -- ~ f s'@, which rewrites the wanted @GF (p s') ~ t0 s'@.
    variableRewrite fixed (a, b, _) =
      case (a, b) of
        (TcTyVar _, TcTyVar _) | not (sameType a b) -> maybe [(a, b)] pure <$> skolemRewrite a b
        (TcTyVar _, _) | containsType a b -> foldOnly a b
        (_, TcTyVar _) | containsType b a -> foldOnly b a
        (TcTyVar _, _) | namesNoFixed b -> do
          family <- isTypeFamilyApplication b
          pure [(a, b) | not family]
        (_, TcTyVar _) | namesNoFixed a -> do
          family <- isTypeFamilyApplication a
          pure [(b, a) | not family]
        _ -> pure []
      where
        namesNoFixed ty = not (any (`tyVarOccursIn` ty) fixed)
        -- The given @b ~ Body b P@ makes each occurrence of @Body b P@
        -- smaller. See 'orient'.
        foldOnly variable application = do
          cyclic <- namesOwnFamily variable application
          pure [(application, variable) | cyclic]
    -- As in GHC, a given between two skolems of one kind rewrites the
    -- skolem of the deeper level to the other one. A meta variable of the
    -- enclosing scope can then get the skolem of that scope as its
    -- solution. The nested matches of @There i <- names@ give @n ~ S n1@
    -- and @n ~ S n2@. Thus the rewrite @n2 ~ n1@ lets the wanted @Idx n2 ~
    -- Idx t0@ fix @t0@ to @n1@, which does not escape. The direction of a
    -- given between skolems of different kinds stays as it is written.
    skolemRewrite a b = case (a, b) of
      (TcTyVar left, TcTyVar right)
        | not (sameType a b) && sameType (tvKind left) (tvKind right) -> do
            leftLevel <- readSkolemLevel left
            rightLevel <- readSkolemLevel right
            pure (Just (if leftLevel >= rightLevel then (a, b) else (b, a)))
      _ -> pure Nothing
    isRigidVariable ty = case ty of
      TcTyVar _ -> True
      _ -> False
    untouchableMeta ty = case ty of
      TcMetaTv unique -> isUntouchableMeta unique
      _ -> pure False
    metasOf ty = case ty of
      TcMetaTv unique -> [unique]
      TcKindedTyCon _ kindArguments -> concatMap metasOf kindArguments
      TcTyConApp _ kindArguments arguments -> concatMap metasOf (kindArguments <> arguments)
      TcFunTy argument result -> metasOf argument <> metasOf result
      TcAppTy function argument -> metasOf function <> metasOf argument
      TcForAllTy _ body -> metasOf body
      TcQualTy _ body -> metasOf body
      _ -> []
    -- A given between two applications of one constructor gives the
    -- equalities of its arguments, as in GHC. A GADT match gives @(r ': rs)
    -- ~ ('(s, t) ': ts)@, and the parts @r ~ '(s, t)@ and @rs ~ ts@ rewrite
    -- the wanted @'(t0, t) ~ r@ to @'(t0, t) ~ '(s, t)@.
    decompose left right = do
      leftIsFamily <- isTypeFamilyApplication left
      rightIsFamily <- isTypeFamilyApplication right
      children <-
        if leftIsFamily || rightIsFamily || isVariable left || isVariable right
          then pure Nothing
          else decomposeNominalEquality left right
      case children of
        Just pairs@(_ : _) -> concat <$> mapM (uncurry decompose) pairs
        _ -> pure [(left, right, ())]
    isVariable ty = case ty of
      TcTyVar _ -> True
      TcMetaTv _ -> True
      _ -> False
    -- The family application of a part and its other side. When both sides
    -- are family applications, each side is a family application of the
    -- part. The givens @Domain a ~ Typed sym@ and @Domain a ~ Domain c@
    -- then give @Domain c ~ Typed sym@, as in GHC. Without this part, no
    -- rewrite applies to @Domain c@, and the wanted @Domain c ~ Typed t0@
    -- stays stuck. The instances for tuples in @syntactic@ need it.
    familySide (left, right, _) = do
      leftIsFamily <- isTypeFamilyApplication left
      rightIsFamily <- isTypeFamilyApplication right
      pure $ case (leftIsFamily, rightIsFamily) of
        (True, False) -> [(left, right)]
        (False, True) -> [(right, left)]
        (True, True) -> [(left, right), (right, left)]
        _ -> []
    -- A rigid variable equal to a family application names that
    -- application: with the given @Sub n m ~ d@ the wanted @Proxy t0 ~
    -- Proxy d@ must bind @t0@ to @d@, not to @Sub n m@, so that the given
    -- @KnownNat d@ still solves the wanted @KnownNat t0@. So the family
    -- application rewrites to the variable, the way every other given
    -- rewrites a family application to its other side.
    --
    -- A variable can occur in a family argument of the other side. The
    -- given @ys ~ (Head ys ': Tail ys)@, which @SameShapeAs (x ': xs) ys@
    -- of @sop-core@ reduces to, rewrites @ys@ in the wanted @(t0 ': t1) ~
    -- ys@ and binds @t0@ to @Head ys@. A rewrite replaces each occurrence
    -- once, so the occurrence in the family argument stays as it is.
    --
    -- When the other side is itself a family application with extra
    -- arguments, as in @b ~ Body b P@ for @type Body b :: Type -> Type@,
    -- both directions are rewrites. The application rewrites to the
    -- variable, thus @Body (Body b P) P@ also becomes @b@. The opposite
    -- direction makes a type larger, and only an unsolved wanted uses it
    -- (see 'unfoldingRewrites'). GHC uses a cycle-breaker variable here.
    --
    -- A given can also fix an untouchable meta variable, as @a ~ Map R
    -- Nat@ does when @a@ is the type index of a binder of the enclosing
    -- scope. As in GHC, such a given rewrites the meta variable.
    orient outside (a, b, _) = do
      aIsFamily <- isTypeFamilyApplication a
      bIsFamily <- isTypeFamilyApplication b
      aUntouchable <- untouchableMeta a
      bUntouchable <- untouchableMeta b
      byLevel <- skolemRewrite a b
      aNamesItself <- namesOwnFamily a b
      bNamesItself <- namesOwnFamily b a
      pure $ case (a, b) of
        _ | Just rewrite <- byLevel -> [rewrite]
        _ | aNamesItself || bNamesItself -> [(b, a), (a, b)]
        (TcMetaTv unique, _)
          | aUntouchable && unique `notElem` metasOf b -> [(a, b)]
        (_, TcMetaTv unique)
          | bUntouchable && unique `notElem` metasOf a -> [(b, a)]
        (TcTyVar tyVar, _)
          | not (outside tyVar b) -> if bIsFamily then [(b, a)] else [(a, b)]
        (_, TcTyVar tyVar)
          | not (outside tyVar a) -> if aIsFamily then [(a, b)] else [(b, a)]
        _ | aIsFamily && not bIsFamily -> [(a, b)]
        _ | bIsFamily && not aIsFamily -> [(b, a)]
        _ -> []

    -- Whether a variable equals a family application that contains the
    -- variable and has more arguments than the family takes.
    namesOwnFamily variable application =
      case variable of
        TcTyVar _
          | containsType variable application -> do
              saturated <- isTypeFamilyApplication application
              headed <- isFamilyHeadedApplication application
              pure (headed && not saturated)
        _ -> pure False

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

-- | Whether two applications of a type family are the same type. When
-- they differ only in open kind arguments, unify these kind arguments
-- first.
--
-- The two sides of an equality have one kind. The kind of @Any \@k@ is
-- @k@, thus @Any \@k1 ~ Any \@k2@ gives @k1 ~ k2@, as in GHC. Without
-- this step, two signatures that each write @MutVar# RealWorld Any@ give
-- two applications of @Any@ with different open levities in their kinds.
-- Nothing else relates these levities before the module boundary
-- defaults them, thus the equality of the two types stays unsolved.
--
-- The step applies only when the visible arguments are the same. A rigid
-- kind argument that differs from the other side does not unify.
alignFamilyKindArguments :: Maybe SourceSpan -> TcType -> TcType -> TcM Bool
alignFamilyKindArguments loc left right
  | sameType left right = pure True
  | otherwise = case (left, right) of
      (TcTyConApp leftCon leftKinds leftArguments, TcTyConApp rightCon rightKinds rightArguments)
        | leftCon == rightCon,
          length leftArguments == length rightArguments,
          and (zipWith sameType leftArguments rightArguments),
          all openOrSame pairs -> do
            mapM_ (uncurry (unifyKindsAt loc)) [(leftKind, rightKind) | (leftKind, rightKind) <- pairs, not (sameType leftKind rightKind)]
            sameType <$> zonkType left <*> zonkType right
        where
          pairs = pairedKindArguments leftKinds rightKinds
      _ -> pure False
  where
    openOrSame (leftKind, rightKind) =
      sameType leftKind rightKind || typeMentionsMeta leftKind || typeMentionsMeta rightKind

-- | Unify the open kinds of the two sides of an equality that waits for a
-- type family application. The result says whether a kind meta-variable
-- got a solution.
--
-- The two sides of an equality have one kind. An equation can match only
-- when it knows the kind arguments of the application. Thus the kind of the
-- other side can be necessary to reduce the application. With
-- @FromInteger :: Natural -> k@, the wanted @FromInteger \@k0 1 ~ FromEnum
-- x@ gives @k0 := Natural@. As in GHC, the wanted @Sing \@k0 (FromInteger
-- \@k0 1) ~ SNat (FromEnum x)@ gives this wanted as one of its parts.
--
-- Only an open kind at the same position of the two kinds gets a solution.
-- Rigid kinds that differ give no error here, because a given can prove
-- that they are equal.
--
-- An application without kind arguments, as a constructor @D@ in the
-- declaration group of a family that reduces to @D a@, gets new kind
-- meta-variables each time that its kind is read. The unification of a
-- variable with such a new variable tells nothing about the kind, thus it
-- is not progress. Otherwise the solver would try the equality again
-- without end.
alignStuckKinds :: Maybe SourceSpan -> TcType -> TcType -> TcM Bool
alignStuckKinds loc left right
  | hasOpenKindArgument left || hasOpenKindArgument right = do
      boundary <- getUniqueBoundary
      leftKind <- tcTypeKind left
      rightKind <- tcTypeKind right
      -- The kind of the right side can solve a meta-variable of the left.
      goZonked (>= boundary) leftKind rightKind
  | otherwise = pure False
  where
    hasOpenKindArgument ty =
      case ty of
        TcTyConApp _ kindArguments _ -> any typeMentionsMeta kindArguments
        TcKindedTyCon _ kindArguments -> any typeMentionsMeta kindArguments
        TcAppTy function _ -> hasOpenKindArgument function
        _ -> False
    go isNew leftKind rightKind
      | sameType leftKind rightKind = pure False
      | otherwise =
          case (leftKind, rightKind) of
            (TcMetaTv leftMeta, TcMetaTv rightMeta)
              -- The older variable can get the solution when only the new one
              -- is tracked. Thus it must not belong to an outer scope.
              | isNew leftMeta || isNew rightMeta -> do
                  untouchable <- (||) <$> isUntouchableMeta leftMeta <*> isUntouchableMeta rightMeta
                  unless untouchable (unifyKindsAt loc leftKind rightKind)
                  pure False
            (TcMetaTv unique, _) -> solve isNew unique rightKind
            (_, TcMetaTv unique) -> solve isNew unique leftKind
            (TcTyConApp leftCon _ leftArguments, TcTyConApp rightCon _ rightArguments)
              | leftCon == rightCon,
                length leftArguments == length rightArguments -> do
                  isFamily <- isTypeFamilyTyCon
                  if isFamily leftCon then pure False else goAll isNew leftArguments rightArguments
            (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
              goAll isNew [leftArgument, leftResult] [rightArgument, rightResult]
            _ -> pure False
    goAll isNew leftKinds rightKinds = or <$> zipWithM (goZonked isNew) leftKinds rightKinds
    -- An earlier pair can solve a meta-variable of this pair.
    goZonked isNew leftKind rightKind = do
      leftKind' <- zonkType leftKind
      rightKind' <- zonkType rightKind
      go isNew leftKind' rightKind'
    solve isNew unique kind = do
      untouchable <- isUntouchableMeta unique
      if untouchable || occursIn unique kind
        then pure False
        else not (isNew unique) <$ unifyKindsAt loc (TcMetaTv unique) kind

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
  | occursIn u ty = do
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
      bound <- if occursIn u solution then pure (EqStuck ct) else solveMetaEq ct u solution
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
                    if occursIn u application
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

-- | The maximum number of rounds in which the givens that fix a variable
-- rewrite the other givens. Each round follows one more link of a chain of
-- givens. A limit keeps a cycle of givens from a loop.
givenSaturationRounds :: Int
givenSaturationRounds = 4

-- | Whether a rigid variable occurs in a type, also in a family argument.
tyVarOccursIn :: TyVarId -> TcType -> Bool
tyVarOccursIn tyVar = go
  where
    go ty = case ty of
      TcTyVar tyVar' -> tvUnique tyVar == tvUnique tyVar'
      TcMetaTv _ -> False
      TcArrowTy -> False
      TcTyLit _ -> False
      TcKindedTyCon _ kindArgs -> any go kindArgs
      TcTyConApp _ kindArgs args -> any go kindArgs || any go args
      TcFunTy a b -> go a || go b
      TcForAllTy _ body -> go body
      TcQualTy _ body -> go body
      TcAppTy f a -> go f || go a

-- | Occurs check: does meta-variable u appear in the type?
occursIn :: Unique -> TcType -> Bool
occursIn u = go
  where
    go (TcMetaTv u') = u == u'
    go TcArrowTy = False
    go (TcTyLit _) = False
    go (TcTyVar _) = False
    go (TcKindedTyCon _ kindArgs) = any go kindArgs
    go (TcTyConApp _ kindArgs args) = any go kindArgs || any go args
    go (TcFunTy a b) = go a || go b
    go (TcForAllTy _ body) = go body
    go (TcQualTy preds body) = any goPred preds || go body
    go (TcAppTy f a) = go f || go a

    goPred (ClassPredApp _ classKindArguments args) = any go (classKindArguments <> args)
    goPred (EqPred a b) = go a || go b
    goPred (IParamPred _ payload) = go payload
    goPred (IrredPred constraint) = go constraint
    goPred (QuantifiedPred variables antecedents consequent) =
      any (go . tvKind) variables || any goPred antecedents || goPred consequent
