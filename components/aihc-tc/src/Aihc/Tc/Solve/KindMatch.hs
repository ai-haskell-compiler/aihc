-- | Matching of the kinds of instance and class variables.
module Aihc.Tc.Solve.KindMatch
  ( matchInstanceKinds,
    matchInstanceKindsWith,
    matchKinds,
    matchVariableKinds,
  )
where

import Aihc.Tc.Kind (bindKindMeta, tcTypeKind, typeVariableUniques, zonkKind)
import Aihc.Tc.Monad (TcM)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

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
  matched <- matchVariableKinds normalKind variables substitution
  case matched of
    Nothing -> pure Nothing
    Just (final, kindMetas) -> do
      mapM_ (uncurry bindKindMeta) kindMetas
      pure (Just final)

-- | Match as 'matchInstanceKindsWith' does, but bind no meta variable. The
-- result has each kind meta that the match needs, with its kind. Without
-- such a meta, the instance matches the types as they are now.
matchVariableKinds :: (TcType -> TcM TcType) -> [TyVarId] -> Map Unique TcType -> TcM (Maybe (Map Unique TcType, [(Unique, TcType)]))
matchVariableKinds normalKind variables substitution =
  fmap (fmap (filter solves)) <$> passes (length variables) (Just (substitution, []))
  where
    solves (unique, kind) = kind /= TcMetaTv unique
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
        patternKind <- zonkKind (tvKind variable)
        case matchKindsFrom current patternKind targetKind of
          Just (next, metas) -> pure (Just (next, kindMetas <> metas))
          Nothing -> do
            -- The result keeps the kinds as they are, not the normal forms.
            normalCurrent <- mapM normalKind (Map.restrictKeys current (Set.fromList (typeVariableUniques patternKind)))
            matched <- matchKindsFrom (normalCurrent <> current) <$> normalKind patternKind <*> normalKind targetKind
            pure (fmap (\(next, metas) -> (current <> next, kindMetas <> metas)) matched)

-- | Match an instance variable's kind against the kind of the type the
-- instance head matched it with.
--
-- A variable of the pattern kind stands for an implicit kind argument of
-- the instance, and an unsolved meta stands for a kind that the wanted has
-- not fixed yet: the match returns the binding that settles it rather than
-- failing. Both kinds must already be zonked.
matchKinds :: TcType -> TcType -> Maybe (Map Unique TcType, [(Unique, TcType)])
matchKinds = matchKindsFrom Map.empty

-- | 'matchKinds' for a pattern whose variables can have a kind already. The
-- result has these kinds too.
--
-- A second kind of a variable must agree with the first one, and a meta of
-- each of them can get its kind from the other. In @instance C (x ': xs)@
-- the wanted @C '[T]@ fixes @k := Type@ through @x :: k@. The tail @'[]@ can
-- have the kind @[k0]@ with an unsolved meta. Then the kind @[Type]@ of @xs@
-- settles @k0@ and does not conflict. A type variable of the wanted is
-- rigid: it agrees only with itself.
matchKindsFrom :: Map Unique TcType -> TcType -> TcType -> Maybe (Map Unique TcType, [(Unique, TcType)])
matchKindsFrom start = go (start, [])
  where
    go (substitution, metas) patternKind targetKind =
      case (patternKind, targetKind) of
        (TcTyVar variable, _) ->
          case Map.lookup (tvUnique variable) substitution of
            Nothing -> Just (Map.insert (tvUnique variable) targetKind substitution, metas)
            Just existing -> (\found -> (substitution, metas <> found)) <$> agree existing targetKind
        (_, TcMetaTv unique) -> Just (substitution, metas <> [(unique, applySubst substitution patternKind)])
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
          let result = Map.alter (const (Map.lookup (tvUnique binder) substitution)) (tvUnique binder) inner
              escapes = or [typeMentionsTyVar variable kind | variable <- [binder, targetBinder], kind <- Map.elems (Map.difference result substitution) <> map snd metas']
          if escapes then Nothing else Just (result, metas')
        _
          | patternKind == targetKind -> Just (substitution, metas)
          | otherwise -> Nothing
    -- The metas that make two kinds without pattern variables equal.
    agree left right =
      case (left, right) of
        _ | left == right -> Just []
        (TcMetaTv unique, _) -> Just [(unique, right)]
        (_, TcMetaTv unique) -> Just [(unique, left)]
        (TcTyConApp tyCon kindArguments arguments, TcTyConApp tyCon' kindArguments' arguments')
          | not (isKindedTyCon left || isKindedTyCon right),
            tyCon == tyCon',
            length arguments == length arguments' ->
              concat <$> mapM (uncurry agree) (pairedKindArguments kindArguments kindArguments' <> zip arguments arguments')
        (TcFunTy argument result, TcFunTy argument' result') -> (<>) <$> agree argument argument' <*> agree result result'
        (TcAppTy function argument, TcAppTy function' argument') -> (<>) <$> agree function function' <*> agree argument argument'
        (TcForAllTy binder body, TcForAllTy binder' body') -> do
          metas <- agree (applySubst (Map.singleton (tvUnique binder) (TcTyVar binder')) body) body'
          if any (typeMentionsTyVar binder' . snd) metas then Nothing else Just metas
        _ -> Nothing
