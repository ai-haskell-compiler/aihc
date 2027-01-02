-- | The proofs for the kind arguments of type constructors.
module Aihc.Tc.Solve.Congruence.Kind
  ( rewriteTyConArguments,
    keepKindArguments,
    rewriteCarriedKinds,
    proveKindWithRules,
    currentKindContext,
    KindContext (..),
    kindArgumentProofs,
    rewrittenKindArguments,
    givenKindProof,
  )
where

import Aihc.Tc.Evidence
import Aihc.Tc.Kind (typeVariableUniques)
import Aihc.Tc.Monad
import Aihc.Tc.Types
import Control.Applicative (Alternative (..))
import Control.Monad (MonadPlus, guard, mapAndUnzipM, zipWithM)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as Set

-- | The result of a rewrite of the arguments of a constructor application,
-- and its proof.
--
-- A rewrite of an argument can change its kind, as the given @m ~
-- 'Method_X@ does for @m :: Method f t@. The kind arguments that the
-- arguments give then change too, as the @t@ of @TMessage \@f \@t m@, and
-- they need a proof. The proof comes from a given kind equality, as
-- @Method f t ~ Method f 'Notification@, or from one of its arguments.
-- An application that keeps its kind arguments gets the kind arguments
-- that the rewritten arguments give. A kind argument that the arguments
-- do not give, as a kind that only the result kind has, stays.
--
-- The caller gives the prover of two kinds. The rewrite fails if the prover
-- does not prove two kind arguments equal.
rewriteTyConArguments :: (MonadPlus f) => KindContext -> (TcType -> TcType -> f Coercion) -> TyCon -> [TcType] -> [TcType] -> [TcType] -> [Coercion] -> f (TcType, Coercion)
rewriteTyConArguments context proveKind constructor kindArguments arguments rewritten proofs
  | tyConKeepsKindArguments constructor && not (null kindArguments) =
      carriedKinds <|> argumentKinds
  | otherwise =
      bareKinds
  where
    rewrittenKinds = rewrittenKindArguments context constructor kindArguments rewritten
    -- The left side of each proof is the kind argument that the
    -- application carries. The arguments before the rewrite do not always
    -- give it. In @HeadLoT \@k \@Type ts@, the given @LoT k' ~ LoT (k ->
    -- Type)@ can relate the kind of the tail @ts :: LoT k'@ to the kind
    -- that @HeadLoT@ needs.
    carriedKinds = do
      kindProofs <- zipWithM proveKind kindArguments rewrittenKinds
      pure (TcTyConApp constructor rewrittenKinds rewritten, tyConAppCongruence constructor arguments proofs kindProofs)
    argumentKinds = do
      kindProofs <- kindArgumentProofs context proveKind constructor arguments rewritten
      if null kindProofs
        then pure (keepKindArguments constructor kindArguments arguments rewritten proofs)
        else do
          guard (length kindProofs == length kindArguments)
          pure (TcTyConApp constructor rewrittenKinds rewritten, tyConAppCongruence constructor arguments proofs (zipWith carriedProof kindArguments kindProofs))
    bareKinds = do
      kindProofs <- kindArgumentProofs context proveKind constructor arguments rewritten
      pure $
        if null kindProofs
          then keepKindArguments constructor kindArguments arguments rewritten proofs
          else (TcTyConApp constructor [] rewritten, TyConAppCo constructor arguments proofs kindProofs)
    -- A reflexive kind proof keeps the kind that the application carries.
    -- A kind argument that no side determines gets the proof 'Refl' of the
    -- scheme binder, and 'rewrittenKindArguments' keeps the carried kind.
    carriedProof carried proof =
      case proof of
        Refl {} -> Refl carried
        _ -> proof

-- | The rewritten application with the kind arguments that it had, and
-- with reflexive proofs for them. 'reduceRewrittenWith' also uses it if a
-- kind proof is missing. Its rules can lack the kind equality, as a rewrite
-- of a dictionary with the family rules alone.
keepKindArguments :: TyCon -> [TcType] -> [TcType] -> [TcType] -> [Coercion] -> (TcType, Coercion)
keepKindArguments constructor kindArguments arguments rewritten proofs =
  (TcTyConApp constructor kindArguments rewritten, tyConAppCongruence constructor arguments proofs (map Refl kindArguments))

-- | Rewrite the kind arguments that an application carries. The arguments
-- are the rewrite, the application and the proof of the rewrites before.
--
-- A family equation and an instance head also compare these kind arguments.
-- The visible arguments do not always give them. The promoted @'IZ \@a
-- \@as@ of @IZ :: Index (a ': as) a@ has no visible argument. The kind of
-- a variable can also give a kind argument, as the @as@ of @'IS \@b \@as
-- i@ for @i :: Index as a@. No rule rewrites the kind of a variable.
rewriteCarriedKinds :: (Applicative f) => (TcType -> f (TcType, Coercion)) -> (TcType, Coercion) -> f (TcType, Coercion)
rewriteCarriedKinds rewrite (current, before) =
  case current of
    TcTyConApp constructor kindArguments@(_ : _) arguments
      | tyConKeepsKindArguments constructor ->
          withKinds constructor kindArguments arguments <$> mapAndUnzipM rewrite kindArguments
    _ -> pure (current, before)
  where
    withKinds constructor kindArguments arguments (rewritten, proofs)
      | and (zipWith sameType rewritten kindArguments) = (current, before)
      | otherwise =
          ( TcTyConApp constructor rewritten arguments,
            before `andThen` tyConAppCongruence constructor arguments (map Refl arguments) proofs
          )
    andThen first second =
      case first of
        Refl _ -> second
        _ -> Trans first second

-- | A proof that two kinds are equal, from the rules and their parts.
proveKindWithRules :: KindContext -> [(TcType, TcType, Coercion)] -> TcType -> TcType -> Maybe Coercion
proveKindWithRules context rules = proveKind
  where
    proveKind left right
      | sameType left right = Just (Refl left)
      | otherwise = provenKind left right <|> congruentKind left right
    -- The two kinds can differ only in their parts. With the given @LoT k
    -- ~ LoT Type@, the kind @Type -> k@ is equal to @Type -> Type@, and no
    -- given has these two kinds.
    congruentKind left right =
      case (left, right) of
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          FunCo <$> proveKind leftArgument rightArgument <*> proveKind leftResult rightResult
        (TcTyCon leftCon leftArgs, TcTyCon rightCon rightArgs)
          | leftCon == rightCon,
            length leftArgs == length rightArgs ->
              tyConAppCongruence leftCon leftArgs
                <$> zipWithM proveKind leftArgs rightArgs
                <*> kindArgumentProofs context proveKind leftCon leftArgs rightArgs
        _ -> Nothing
    provenKind left right =
      listToMaybe [proof | (a, b, proof) <- concatMap kindParts both, sameType a left, sameType b right]
    -- An equality and the equalities of its parts. The given @LoT (k ->
    -- Type) ~ LoT (k -> k')@ gives @Type ~ k'@ from its second level.
    kindParts equality@(a, b, proof) =
      equality : case (a, b) of
        (TcTyCon leftCon leftArgs, TcTyCon rightCon rightArgs)
          | leftCon == rightCon,
            length leftArgs == length rightArgs ->
              projections proof (zip leftArgs rightArgs)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          projections proof [(leftArgument, rightArgument), (leftResult, rightResult)]
        _ -> []
    projections proof pairs =
      concat [kindParts (a, b, NthCo index proof) | (index, (a, b)) <- zip [0 ..] (reverse pairs)]
    both = rules <> [(b, a, Sym proof) | (a, b, proof) <- rules]

-- | The kinds of the current module, for a strict proof of kind arguments.
currentKindContext :: TcM KindContext
currentKindContext = do
  kinds <- getKinds
  kindEnv <- getKindLookup
  pure (KindContext kinds kindEnv Nothing)

-- | The kinds that congruence needs to find the implicit kind arguments
-- of a type constructor application. The function rewrites a kind with
-- the kind equalities that the givens imply. These equalities have no
-- evidence of their own (see 'Aihc.Tc.Kind.refineGivenKind'). Without
-- the function, each kind argument needs a proof.
data KindContext = KindContext TcKinds KindLookup (Maybe (TcType -> TcType))

-- | Prove the implicit kind arguments of the two sides equal.
--
-- Heterogeneous arguments can give the two sides different kind
-- arguments, as in @a ~~ a@ and @a ~~ b@ with @a :: k0@ and @b :: k1@.
-- A proof of @k0 ~ k1@ from the graph then relates the kind arguments.
-- When the kind arguments are equal, the list is empty.
--
-- Two kind arguments that differ need a proof. Without one, the sides are
-- not proved equal yet: the closure can find the proof later, from a
-- projection of a given. A GADT match gives @Method t ~ Method 'KN@ and
-- @m ~ 'MN@. The proof of @C \@t m ~ C \@'KN 'MN@ then needs @t ~ 'KN@,
-- which the projection of the first given gives. A reflexive kind proof
-- would give an ill-kinded coercion.
kindArgumentProofs :: (Alternative f) => KindContext -> (TcType -> TcType -> f Coercion) -> TyCon -> [TcType] -> [TcType] -> f [Coercion]
kindArgumentProofs (KindContext kinds kindEnv refineKind) prove tyCon leftArgs rightArgs
  | tyConIsMonokinded tyCon = pure []
  | otherwise = case (kindEnv (tyConKey tyCon), kindArguments leftArgs, kindArguments rightArgs) of
    (Just (ForAll quantified _ _), Right leftKinds, Right rightKinds)
      | any (differs leftKinds rightKinds) quantified ->
          traverse (proof leftKinds rightKinds) quantified
    _ -> pure []
  where
    -- The arguments alone do not always determine a kind argument. In
    -- the partial application @M1 (K1 a)@, the kind of @K1 a@ contains
    -- the kind variable of 'K1' itself. A kind that contains such a
    -- variable is not a kind argument, and it gets no proof.
    kindArguments arguments = do
      checked <- typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing
      let open = Set.fromList (concatMap (argumentKindVariablesWith kindEnv) arguments)
          determined kind = not (any (`Set.member` open) (typeVariableUniques kind))
      pure (Map.filter determined (tcInvisibleKindSubstitution checked))
    differs leftKinds rightKinds tyVar =
      case (Map.lookup (tvUnique tyVar) leftKinds, Map.lookup (tvUnique tyVar) rightKinds) of
        (Just leftKind, Just rightKind) -> not (sameType leftKind rightKind)
        _ -> False
    -- A kind argument that only one side determines stays reflexive.
    proof leftKinds rightKinds tyVar =
      case (Map.lookup (tvUnique tyVar) leftKinds, Map.lookup (tvUnique tyVar) rightKinds) of
        (Just leftKind, Just rightKind)
          | sameType leftKind rightKind -> pure (Refl leftKind)
          | otherwise -> prove leftKind rightKind <|> maybe empty pure (givenKindProof refineKind leftKind rightKind)
        (Just leftKind, Nothing) -> pure (Refl leftKind)
        (Nothing, Just rightKind) -> pure (Refl rightKind)
        _ -> pure (Refl (TcTyVar tyVar))

-- | The kind arguments of an application whose arguments a rewrite
-- changed. A kind argument that the new arguments give takes that kind.
-- Another kind argument stays.
rewrittenKindArguments :: KindContext -> TyCon -> [TcType] -> [TcType] -> [TcType]
rewrittenKindArguments _ _ [] _ = []
rewrittenKindArguments (KindContext kinds kindEnv _) tyCon kindArguments arguments =
  case (kindEnv (tyConKey tyCon), typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing) of
    (Just (ForAll quantified _ _), Right checked)
      | length quantified == length kindArguments ->
          let open = Set.fromList (concatMap (argumentKindVariablesWith kindEnv) arguments)
              determined kind = not (any (`Set.member` open) (typeVariableUniques kind))
              given = Map.filter determined (tcInvisibleKindSubstitution checked)
           in zipWith (\tyVar kind -> fromMaybe kind (Map.lookup (tvUnique tyVar) given)) quantified kindArguments
    _ -> kindArguments

-- | A reflexive proof of two kinds that the kind equalities of the givens
-- make equal. The given @v ~~ v'@ with @v :: k -> TYPE rep@ and @v' ::
-- Type -> Type@ gives @k ~ Type@. Thus @Codensity \@k v@ and @Codensity
-- \@Type v'@ are equal, as in the instances of @Control.Monad.Codensity@.
-- The type checker keeps no evidence for such a kind equality.
givenKindProof :: Maybe (TcType -> TcType) -> TcType -> TcType -> Maybe Coercion
givenKindProof refineKind leftKind rightKind = do
  refine <- refineKind
  if sameType (refine leftKind) (refine rightKind) then Just (Refl leftKind) else Nothing
