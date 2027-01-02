-- | Equalities that one unification solves.
module Aihc.Tc.Solve.Equality.Simple
  ( solveSimpleEquality,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Constraint
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (kindedTyConAt, predicateKindsMentionMeta, tcTypeKind, unifyKindsAt)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (allGivenEqualities)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (when)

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
          if any isEqualityPred givens || any predicateKindsMentionMeta givens
            then pure False
            else null <$> allGivenEqualities givens
        solved <- if plain then unifySimple (ctLoc ct) left right else pure False
        when solved $
          bindEvidence (ctEvVar ct) (EvCoercion (Refl (reflexiveWitness left right)))
        pure solved
  _ -> pure False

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
