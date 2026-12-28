-- | Unification of types.
--
-- Handles meta-variable solving with occurs check.
module Aihc.Tc.Unify
  ( unify,
    unifyDeferring,
    unifyDeferringUnderGivens,
    unifyTypes,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Constraint (CtOrigin (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Kind (kindedTyConAt, refineGivenTyVarKinds, tcTypeKind, unifyKindsAt, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyApplication, occursOutsideFamilies, reduceForOuterMeta, reduceTypeFamilies, unsaturateFamilyApplication, waitsForReduction)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Data.Map.Strict qualified as Map

-- | Unify two types, recording the solution and emitting an error if
-- they are incompatible.
unify :: Maybe SourceSpan -> CtOrigin -> TcType -> TcType -> TcM ()
unify loc origin t1 t2 = do
  stuck <- unifyDeferring loc origin t1 t2
  mapM_ reportStuck stuck
  where
    reportStuck (left, right) =
      emitError loc (UnificationError left right origin Nothing)

-- | Unify two types, returning the equalities that a saturated type
-- family application no equation reduces yet leaves undecided.
--
-- Such an equality must not be decomposed or rejected: the application
-- may still reduce once a meta variable of its arguments is solved,
-- which can happen long after this unification. The caller turns the
-- result into wanted constraints for the solver.
unifyDeferring :: Maybe SourceSpan -> CtOrigin -> TcType -> TcType -> TcM [(TcType, TcType)]
unifyDeferring loc origin t1 t2 = do
  t1' <- zonkType t1 >>= reduceTypeFamilies
  t2' <- zonkType t2 >>= reduceTypeFamilies
  result <- unifyCollecting loc t1' t2'
  case result of
    Left err -> reportUnifyError loc origin err >> pure []
    -- The rest of the unification may have solved the meta variables
    -- that kept an application from reducing, so retry before deferring.
    Right deferred -> concat <$> mapM retry deferred
  where
    retry (left, right) = do
      left' <- zonkType left >>= reduceTypeFamilies
      right' <- zonkType right >>= reduceTypeFamilies
      if equalType left' left && equalType right' right
        then pure [(left, right)]
        else do
          -- A pair that is still stuck stays deferred: only the solver can
          -- improve it, for example from a type family injectivity
          -- annotation.
          result <- unifyCollecting loc left' right'
          case result of
            Right deferred -> concat <$> mapM retry deferred
            Left err -> reportUnifyError loc origin err >> pure []

-- | Unify two types as 'unifyDeferring' does, but return each equality
-- that a type family application holds back without a retry. A caller
-- with givens in scope uses it: a given can prove such an equality when
-- no solution of a meta variable can, as the given @StM m a ~ a@ proves
-- @StM m a ~ a@. A pair that does not unify is returned too, for the same
-- reason. The caller makes each returned pair a wanted equality.
unifyDeferringUnderGivens :: Maybe SourceSpan -> TcType -> TcType -> TcM [(TcType, TcType)]
unifyDeferringUnderGivens loc t1 t2 = do
  t1' <- zonkType t1 >>= reduceTypeFamilies
  t2' <- zonkType t2 >>= reduceTypeFamilies
  result <- unifyCollecting loc t1' t2'
  case result of
    -- A given equality can prove what the unifier cannot, as the given
    -- @s ~ a@ proves @s ~ a@. The solver then decides the pair under the
    -- givens and reports it when they do not prove it.
    Left _ -> pure [(t1', t2')]
    Right deferred -> pure deferred

reportUnifyError :: Maybe SourceSpan -> CtOrigin -> TcErrorKind -> TcM ()
reportUnifyError loc origin err =
  case err of
    UnificationError left right _ provenance ->
      emitError loc (UnificationError left right origin provenance)
    _ -> emitError loc err

-- | Attempt to unify two types, returning an error kind on failure.
unifyTypes :: TcType -> TcType -> TcM (Either TcErrorKind ())
unifyTypes = unifyTypesAt Nothing

-- | Attempt to unify two types. A kind mismatch is reported at the span.
unifyTypesAt :: Maybe SourceSpan -> TcType -> TcType -> TcM (Either TcErrorKind ())
unifyTypesAt loc t1 t2 = do
  result <- unifyCollecting loc t1 t2
  case result of
    Left err -> pure (Left err)
    Right deferred -> retryDeferred loc deferred

-- | Unify two types, collecting the pairs that a type family application
-- no equation reduces yet has held back.
unifyCollecting :: Maybe SourceSpan -> TcType -> TcType -> TcM (Either TcErrorKind [(TcType, TcType)])
unifyCollecting _ (TcMetaTv u1) (TcMetaTv u2)
  | u1 == u2 = pure (Right [])
-- A decomposition does not zonk its parts, so an earlier pair of the same
-- decomposition can have solved the meta variable. The solution is then
-- unified, and it is never written over.
unifyCollecting loc (TcMetaTv u) ty = do
  solution <- readMetaTv u
  case solution of
    Just solved -> unifyCollecting loc solved ty
    Nothing -> unifyMetaTv loc u ty
unifyCollecting loc ty (TcMetaTv u) = do
  solution <- readMetaTv u
  case solution of
    Just solved -> unifyCollecting loc ty solved
    Nothing -> unifyMetaTv loc u ty
unifyCollecting _ (TcTyVar v1) (TcTyVar v2)
  -- One variable whose two occurrences carry different kinds (a given
  -- kind refinement rewrites the kinds of occurrences) is still one
  -- variable.
  | sameTyVar v1 v2 = pure (Right [])
-- Two polymorphic types are equal up to the names of their bound
-- variables. The solver uses the same rule for a wanted equality. A meta
-- variable in the bodies can then get a solution, as @α@ does in
-- @(forall d. P d -> α) ~ (forall d. P d -> a)@.
unifyCollecting loc (TcForAllTy v1 b1) (TcForAllTy v2 b2) =
  unifyCollecting loc b1 (applySubst (Map.singleton (tvUnique v2) (TcTyVar v1)) b2)
unifyCollecting loc t1 t2
  | equalType t1 t2 = pure (Right [])
  | otherwise = do
      stuck <- isStuckFamilyEquality t1 t2
      if stuck
        then pure (Right [(t1, t2)])
        else do
          children <- decomposeNominalEquality t1 t2
          case children of
            Just pairs -> fmap concat . sequence <$> mapM (uncurry (unifyCollecting loc)) pairs
            Nothing -> pure (Left (UnificationError t1 t2 (UnifyOrigin Nothing) Nothing))

-- | Whether either side is a saturated type family application that no
-- equation reduces. Decomposing such an equality is unsound: the
-- application may still reduce once its arguments are known.
isStuckFamilyEquality :: TcType -> TcType -> TcM Bool
isStuckFamilyEquality t1 t2 = do
  left <- unsaturateFamilyApplication t1 >>= isTypeFamilyApplication
  right <- unsaturateFamilyApplication t2 >>= isTypeFamilyApplication
  pure (left || right)

-- | Retry the equalities that a stuck type family application held back.
-- Unifying the other pairs may have solved the meta variables that kept
-- the application from reducing.
retryDeferred :: Maybe SourceSpan -> [(TcType, TcType)] -> TcM (Either TcErrorKind ())
retryDeferred loc pairs = sequence_ <$> mapM retryOne pairs
  where
    retryOne (t1, t2) = do
      t1' <- zonkType t1 >>= reduceTypeFamilies
      t2' <- zonkType t2 >>= reduceTypeFamilies
      if equalType t1' t1 && equalType t2' t2
        then pure (Left (UnificationError t1 t2 (UnifyOrigin Nothing) Nothing))
        else unifyTypesAt loc t1' t2'

-- | Unify a meta-variable with a type, performing the occurs check.
--
-- When the meta-variable occurs only in the arguments of type family
-- applications, the result holds the equality back: a reduction of the
-- family can remove the occurrence.
unifyMetaTv :: Maybe SourceSpan -> Unique -> TcType -> TcM (Either TcErrorKind [(TcType, TcType)])
unifyMetaTv loc u ty = do
  -- An untouchable meta variable does not get a solution (see
  -- 'isUntouchableMeta'). A touchable meta variable on the other side
  -- gets the untouchable one. Else the pair waits for the solver, as a
  -- pair that a family application holds back does.
  untouchable <- isUntouchableMeta u
  if not untouchable
    then unifyTouchableMetaTv loc u ty
    else do
      ty' <- zonkType ty
      case ty' of
        TcMetaTv other
          | other == u -> pure (Right [])
          | otherwise -> do
              otherUntouchable <- isUntouchableMeta other
              if otherUntouchable
                then pure (Right [(TcMetaTv u, ty')])
                else unifyTouchableMetaTv loc other (TcMetaTv u)
        _ -> pure (Right [(TcMetaTv u, ty')])

unifyTouchableMetaTv :: Maybe SourceSpan -> Unique -> TcType -> TcM (Either TcErrorKind [(TcType, TcType)])
unifyTouchableMetaTv loc u ty = do
  metaKind <- readMetaTvKind u
  ty' <- zonkType ty >>= refineGivenTyVarKinds metaKind >>= reduceForOuterMeta u
  waits <- waitsForReduction u ty'
  outside <- occursOutsideFamilies
  -- A type abstraction is not a polytype, and only it takes arguments (see
  -- 'typeAbstraction').
  polytype <- if isPolyType ty' then not . isAbstractionKind <$> zonkKind metaKind else pure False
  case ty' of
    TcMetaTv u' | u == u' -> pure (Right [])
    _
      | outside u ty' -> pure $ Left $ OccursCheckError (TcMetaTv u) ty'
      | waits || occursIn u ty' -> pure (Right [(TcMetaTv u, ty')])
      -- A meta-variable stands for a monotype. Binding it to a polytype
      -- would let inference guess an impredicative instantiation.
      | polytype -> pure $ Left $ UnificationError (TcMetaTv u) ty' (UnifyOrigin Nothing) Nothing
      | otherwise -> do
          declaredKind <- readMetaTvKind u
          -- A bare poly-kinded constructor keeps the kind of the meta.
          -- Decomposing @t a b ~ Tagged s b@ solves @t@ with @Tagged@, and
          -- only the kind of @t@ tells the kind of that @Tagged@.
          solved <- kindedTyConAt declaredKind ty'
          solvedKind <- tcTypeKind solved
          unifyKindsAt loc declaredKind solvedKind
          writeMetaTv u solved
          pure (Right [])

-- | Check whether a meta-variable occurs in a type (occurs check).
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
