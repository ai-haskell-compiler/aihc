-- | Pure structural operations on checked types.
--
-- Only pattern variables can receive substitutions.
-- This module does not solve constraints or reduce type families.
module Aihc.Tc.Match (matchTypes, matchConstructorResult, matchInstanceHead, openHeadKinds) where

import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | Match pattern types against target types. The type variables of the
-- patterns are the pattern variables.
matchTypes :: [TcType] -> [TcType] -> Maybe (Map Unique TcType)
matchTypes = matchTypesWith ExactKinds

-- | Match the result type of a constructor against a use of the type. The
-- variables are the universal variables of the constructor. A kind variable
-- can be only in the kind of one of them. Then the kind of its argument
-- gives the kind variable. In @newtype HT (key :: k -> Type) = HT (Box
-- (Some \@k key))@, the use @HT W@ gives @key@, and the kind of @W@ gives
-- @k@. The field type needs both.
matchConstructorResult :: TcKinds -> KindLookup -> [TyVarId] -> TcType -> TcType -> Maybe (Map Unique TcType)
matchConstructorResult kinds lookupKind variables resultType useType = do
  substitution <- matchTypes [resultType] [useType]
  let kindMatches =
        [ found
        | variable <- variables,
          Just argument <- [Map.lookup (tvUnique variable) substitution],
          Right argumentKind <- [typeKindWith kinds lookupKind argument],
          Just found <- [matchTypes [tvKind variable] [argumentKind]]
        ]
  pure (Map.unions (substitution : kindMatches))

-- | Match an instance head against the arguments of a wanted. A kind
-- argument of the wanted that is still an unsolved meta variable matches
-- each kind argument of the head. The match of the kinds of the instance
-- variables then settles the meta (see 'matchInstanceKinds'). The wanted
-- @Prim (Ptr \@k0 t1)@ thus matches the head @Prim (Ptr \@Type a)@ of a
-- module without PolyKinds. Family equations do not use this rule: an
-- open kind keeps a family application stuck.
matchInstanceHead :: [TcType] -> [TcType] -> Maybe (Map Unique TcType)
matchInstanceHead = matchTypesWith OpenKindMetas

-- | The kind arguments of a wanted that 'matchInstanceHead' did not
-- match, each with the kind argument of the head at the same place. Give
-- the head after the substitution of the match. Each meta then gets the
-- kind of the head: in @C (SWrappedSing \@k0 \@fst ws)@, the instance
-- @C (SWrappedSing (ws :: WrappedSing (a :: k)))@ binds @k@ through the
-- kind of @a@, and @k0@ must become the same kind.
openHeadKinds :: [TcType] -> [TcType] -> [(Unique, TcType)]
openHeadKinds patterns targets = concat (zipWith go patterns targets)
  where
    go pattern target =
      case (pattern, target) of
        (TcTyConApp tc kindArgs args, TcTyConApp targetTc targetKindArgs targetArgs)
          | tc == targetTc,
            length args == length targetArgs ->
              concat [open patternKind targetKind | (patternKind, targetKind) <- pairedKindArguments kindArgs targetKindArgs]
                <> concat (zipWith go args targetArgs)
        (TcFunTy a b, TcFunTy targetA targetB) -> go a targetA <> go b targetB
        (TcAppTy f a, TcAppTy targetF targetA) -> go f targetF <> go a targetA
        (TcAppTy f a, TcTyConApp targetTc targetKindArgs targetArgs@(_ : _)) ->
          go f (TcTyConApp targetTc targetKindArgs (init targetArgs)) <> go a (last targetArgs)
        (TcTyConApp tc kindArgs args@(_ : _), TcAppTy targetF targetA) ->
          go (TcTyConApp tc kindArgs (init args)) targetF <> go (last args) targetA
        _ -> []
    open patternKind targetKind =
      case targetKind of
        TcMetaTv unique
          | patternKind /= targetKind -> [(unique, patternKind)]
        _ -> go patternKind targetKind

-- | How a match treats an unsolved kind meta of the target.
data KindMode = ExactKinds | OpenKindMetas

matchTypesWith :: KindMode -> [TcType] -> [TcType] -> Maybe (Map Unique TcType)
matchTypesWith mode patterns targets
  | sameLength patterns targets = matchPairs (matchOneWith mode) Map.empty patterns targets
  | otherwise = Nothing

-- | Whether two lists have the same length.
sameLength :: [a] -> [b] -> Bool
sameLength (_ : left) (_ : right) = sameLength left right
sameLength [] [] = True
sameLength _ _ = False

-- | Match two lists of the same length from left to right. The walk makes
-- no list of pairs, because most instance heads do not match.
matchPairs :: (Map Unique TcType -> (TcType, TcType) -> Maybe (Map Unique TcType)) -> Map Unique TcType -> [TcType] -> [TcType] -> Maybe (Map Unique TcType)
matchPairs matchOne = go
  where
    go subst (pattern : patterns) (target : targets) =
      case matchOne subst (pattern, target) of
        Just subst' -> go subst' patterns targets
        Nothing -> Nothing
    go subst _ _ = Just subst

matchOneWith :: KindMode -> Map Unique TcType -> (TcType, TcType) -> Maybe (Map Unique TcType)
matchOneWith mode = matchOne
  where
    matchOne :: Map Unique TcType -> (TcType, TcType) -> Maybe (Map Unique TcType)
    matchOne subst (TcTyVar tv, target) =
      case Map.lookup (tvUnique tv) subst of
        Nothing -> Just (Map.insert (tvUnique tv) target subst)
        Just existing
          -- A second occurrence of a variable must have the same type. A
          -- bare constructor can have its kind arguments at one occurrence
          -- only, as the @':@ of a family result against a written @':@.
          | sameType existing target -> Just subst
          | otherwise -> Nothing
    matchOne subst (TcTyConApp tc kindArgs args, TcTyConApp targetTc targetKindArgs targetArgs)
      | tc == targetTc,
        sameLength args targetArgs = do
          subst' <- case kindArgs of
            [] -> Just subst
            _ -> foldM matchOne subst [pair | pair <- pairedKindArguments kindArgs targetKindArgs, not (openKind pair)]
          matchPairs matchOne subst' args targetArgs
    matchOne subst (TcFunTy a b, TcFunTy targetA targetB) =
      matchOne subst (a, targetA) >>= \subst' -> matchOne subst' (b, targetB)
    matchOne subst (TcAppTy f a, TcAppTy targetF targetA) =
      matchOne subst (f, targetF) >>= \subst' -> matchOne subst' (a, targetA)
    -- A pattern application @t m@ matches a saturated constructor application
    -- @CmdM m@: the head takes all arguments but the last one.
    matchOne subst (TcAppTy f a, TcTyConApp targetTc targetKindArgs targetArgs@(_ : _)) =
      matchOne subst (f, TcTyConApp targetTc targetKindArgs (init targetArgs)) >>= \subst' -> matchOne subst' (a, last targetArgs)
    -- A constructor pattern @Rec l r@ matches the same application written as
    -- a spine, as a use site that kinds the constructor writes it: the last
    -- argument against the last application.
    matchOne subst (TcTyConApp tc kindArgs args@(_ : _), TcAppTy targetF targetA) =
      matchOne subst (TcTyConApp tc kindArgs (init args), targetF) >>= \subst' -> matchOne subst' (last args, targetA)
    -- Two quantified types match when their bodies do, with the pattern's
    -- bound variable standing for the target's. A default signature and its
    -- method share @forall a. f a -> e (g a)@ with different binders. The bound
    -- variable must not escape into the binding of a pattern variable.
    matchOne subst (TcForAllTy tv body, TcForAllTy targetTv targetBody) = do
      inner <- matchOne (Map.insert (tvUnique tv) (TcTyVar targetTv) subst) (body, targetBody)
      let result = maybe (Map.delete (tvUnique tv) inner) (\previous -> Map.insert (tvUnique tv) previous inner) (Map.lookup (tvUnique tv) subst)
          escapes = or [typeMentionsTyVar targetTv bound | (unique, bound) <- Map.toList result, Map.lookup unique subst /= Just bound]
      if escapes then Nothing else Just result
    -- A qualified type matches when its constraints and its body do, as the
    -- @Functor f =>@ of a higher-rank argument @(forall f. Functor f => f i ->
    -- f i)@ in a default signature and in its method.
    matchOne subst (TcQualTy predicates body, TcQualTy targetPredicates targetBody)
      | length predicates == length targetPredicates = do
          subst' <- foldM matchPred subst (zip predicates targetPredicates)
          matchOne subst' (body, targetBody)
    matchOne subst (patternTy, targetTy)
      | patternTy == targetTy = Just subst
      | otherwise = Nothing
    openKind (_, target) = case (mode, target) of
      (OpenKindMetas, TcMetaTv _) -> True
      _ -> False
    matchPred = matchPredWith matchOne

matchPredWith :: (Map Unique TcType -> (TcType, TcType) -> Maybe (Map Unique TcType)) -> Map Unique TcType -> (Pred, Pred) -> Maybe (Map Unique TcType)
matchPredWith matchOne subst predicates =
  case predicates of
    (ClassPred tc args, ClassPred targetTc targetArgs)
      | tc == targetTc,
        sameLength args targetArgs ->
          matchPairs matchOne subst args targetArgs
    (EqPred left right, EqPred targetLeft targetRight) ->
      foldM matchOne subst [(left, targetLeft), (right, targetRight)]
    (IParamPred name payload, IParamPred targetName targetPayload)
      | name == targetName -> matchOne subst (payload, targetPayload)
    (IrredPred constraint, IrredPred targetConstraint) ->
      matchOne subst (constraint, targetConstraint)
    (patternPredicate, targetPredicate)
      | patternPredicate == targetPredicate -> Just subst
      | otherwise -> Nothing
