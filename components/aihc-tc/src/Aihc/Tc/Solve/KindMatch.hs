-- | Matching of the kinds of instance and class variables.
module Aihc.Tc.Solve.KindMatch
  ( matchInstanceKinds,
    matchInstanceKindsWith,
    matchKinds,
  )
where

import Aihc.Tc.Kind (bindKindMeta, tcTypeKind, zonkKind)
import Aihc.Tc.Monad (TcM)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | Include implicit kind arguments in instance evidence.
--
-- Matching also fixes the kind metas that the instance determines. A wanted
-- can reach the solver before its kinds are settled: a type argument
-- instantiated from a poly-kinded signature carries a kind meta until
-- something forces it, and choosing the instance is what forces it.
matchInstanceKinds :: [TyVarId] -> Map Unique TcType -> TcM (Maybe (Map Unique TcType))
matchInstanceKinds = matchInstanceKindsWith pure

-- | Match as 'matchInstanceKinds' does, with the kinds equal if they have
-- the same normal form. The first argument gives the normal form of a kind.
--
-- The givens can make two kinds equal, but no rewrite changes the kind of a
-- variable. With @a :: k@ and the given @k ~ Type@, the normal form of @R
-- \@k a@ is @R \@Type a@. The head @R \@j b@ of an instance then gets @j :=
-- Type@ and @b := a@, and the kind of @a@ is still @k@. The instance is
-- correct, because the given makes @k@ and @Type@ equal.
matchInstanceKindsWith :: (TcType -> TcM TcType) -> [TyVarId] -> Map Unique TcType -> TcM (Maybe (Map Unique TcType))
matchInstanceKindsWith normalKind variables substitution = do
  matched <- passes (length variables) (Just (substitution, []))
  case matched of
    Nothing -> pure Nothing
    Just (final, kindMetas) -> do
      mapM_ (uncurry bindKindMeta) kindMetas
      pure (Just final)
  where
    -- A later variable can bind an earlier one through its kind: in
    -- @instance C (SWrappedSing (ws :: WrappedSing (a :: k)))@ the kind of
    -- @ws@ binds @a@, and only then the kind of @a@ binds @k@. Thus the
    -- pass repeats while it binds more variables. Each pass matches the
    -- kind of each bound variable again, so the metas of the last pass
    -- are the complete list.
    passes remaining start = do
      result <- foldM extend (fmap (\(current, _) -> (current, [])) start) variables
      case (result, start) of
        (Just (next, _), Just (previous, _))
          | remaining > 1,
            Map.size next > Map.size previous ->
              passes (remaining - 1 :: Int) result
        _ -> pure result
    extend Nothing _ = pure Nothing
    extend (Just (current, kindMetas)) variable = case Map.lookup (tvUnique variable) current of
      Nothing -> pure (Just (current, kindMetas))
      Just target -> do
        targetKind <- tcTypeKind target >>= zonkKind
        -- A kind variable that an earlier variable fixed has its binding
        -- in the kind of this variable. In @instance C (x ': xs)@ the
        -- wanted @C '[T]@ fixes @k := Type@ through @x :: k@. The tail
        -- @'[]@ can have the kind @[k0]@ with an unsolved meta. Then the
        -- kind @[Type]@ of @xs@ settles @k0@ and does not conflict.
        patternKind <- zonkKind (applySubst current (tvKind variable))
        let match pattern' target' = do
              (inferred, metas) <- matchKinds pattern' target'
              merged <- foldM merge current (Map.toList inferred)
              pure (merged, kindMetas <> metas)
        case match patternKind targetKind of
          Just matched -> pure (Just matched)
          Nothing -> match <$> normalKind patternKind <*> normalKind targetKind
    merge current (key, ty) = case Map.lookup key current of
      Just existing | existing /= ty -> Nothing
      _ -> Just (Map.insert key ty current)

-- | Match an instance variable's kind against the kind of the type the
-- instance head matched it with.
--
-- A variable in either kind stands for an implicit kind argument of the
-- instance, and an unsolved meta stands for a kind that the wanted has not
-- fixed yet: the match returns the binding that settles it rather than
-- failing. Both kinds must already be zonked.
matchKinds :: TcType -> TcType -> Maybe (Map Unique TcType, [(Unique, TcType)])
matchKinds = go (Map.empty, [])
  where
    go (substitution, metas) patternKind targetKind =
      case (patternKind, targetKind) of
        (TcTyVar variable, _) ->
          case Map.lookup (tvUnique variable) substitution of
            Nothing -> Just (Map.insert (tvUnique variable) targetKind substitution, metas)
            Just existing
              | existing == targetKind -> Just (substitution, metas)
              | otherwise -> Nothing
        (_, TcMetaTv unique) -> Just (substitution, metas <> [(unique, patternKind)])
        (TcMetaTv unique, _) -> Just (substitution, metas <> [(unique, targetKind)])
        (TcTyConApp tyCon kindArguments arguments, TcTyConApp targetTyCon targetKindArguments targetArguments)
          | not (isKindedTyCon patternKind || isKindedTyCon targetKind),
            tyCon == targetTyCon,
            length arguments == length targetArguments ->
              foldM (uncurry . go) (substitution, metas) (pairedKindArguments kindArguments targetKindArguments <> zip arguments targetArguments)
        (TcFunTy argument result, TcFunTy targetArgument targetResult) ->
          go (substitution, metas) argument targetArgument
            >>= \next -> go next result targetResult
        (TcAppTy function argument, TcAppTy targetFunction targetArgument) ->
          go (substitution, metas) function targetFunction
            >>= \next -> go next argument targetArgument
        -- Two @forall@ kinds match up to the names of their variables. The
        -- variables must not go into a binding or a meta solution.
        (TcForAllTy binder body, TcForAllTy targetBinder targetBody) -> do
          (inner, metas') <- go (Map.insert (tvUnique binder) (TcTyVar targetBinder) substitution, metas) body targetBody
          let result = Map.delete (tvUnique binder) inner
              escapes = or [typeMentionsTyVar variable kind | variable <- [binder, targetBinder], kind <- Map.elems result <> map snd metas']
          if escapes then Nothing else Just (result, metas')
        _
          | patternKind == targetKind -> Just (substitution, metas)
          | otherwise -> Nothing
