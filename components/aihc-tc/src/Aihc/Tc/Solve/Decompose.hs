-- | Structural rules for nominal equality.
module Aihc.Tc.Solve.Decompose
  ( decomposeNominalEquality,
    isApplicationSplit,
    projectNominalEquality,
    projectApplication,
    predicateArgumentPairs,
  )
where

import Aihc.Tc.Env (TyConInfo (..))
import Aihc.Tc.Evidence (Coercion (..))
import Aihc.Tc.Kind (kindedTyConUse, tcTypeKind, unifyKinds, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, unsaturateFamilyApplication)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

-- | Whether 'decomposeNominalEquality' splits the two types as an
-- application @f a ~ g b@, into the functions and the arguments. The parts
-- then need 'LeftCo' and 'RightCo', not 'NthCo'. A family application with
-- extra arguments is such an application: @OpC rep rep@ is @(OpC rep) rep@,
-- and with @MemOp inner rep@ it gives @OpC rep ~ MemOp inner@.
isApplicationSplit :: TcType -> TcType -> TcM Bool
isApplicationSplit left right = do
  left' <- unsaturateFamilyApplication left
  right' <- unsaturateFamilyApplication right
  pure (isApplication left' || isApplication right')
  where
    isApplication ty =
      case ty of
        TcAppTy {} -> True
        _ -> False

-- | Return the equalities that the outer type structure permits.
-- A saturated family application is opaque. Extra arguments can decompose.
-- The caller must preserve evidence and apply these rules to each child.
decomposeNominalEquality :: TcType -> TcType -> TcM (Maybe [(TcType, TcType)])
decomposeNominalEquality rawLeft rawRight = do
  left <- unsaturateFamilyApplication rawLeft
  right <- unsaturateFamilyApplication rawRight
  isFamily <- isTypeFamilyTyCon
  let familyHead (TcTyCon tyCon _) = isFamily tyCon
      familyHead _ = False
  if familyHead left || familyHead right
    then pure Nothing
    else decompose left right
  where
    decompose (TcTyConApp leftCon leftKinds leftArgs) (TcTyConApp rightCon rightKinds rightArgs)
      | leftCon == rightCon,
        length leftArgs == length rightArgs =
          pure (Just (pairedKindArguments leftKinds rightKinds <> zip leftArgs rightArgs))
    decompose (TcFunTy leftArg leftResult) (TcFunTy rightArg rightResult) =
      pure (Just [(leftArg, rightArg), (leftResult, rightResult)])
    decompose (TcAppTy function argument) (TcFunTy domain range) = do
      arrow <- arrowType
      pure (Just [(function, TcAppTy arrow domain), (argument, range)])
    decompose (TcFunTy domain range) (TcAppTy function argument) = do
      arrow <- arrowType
      pure (Just [(TcAppTy arrow domain, function), (range, argument)])
    decompose (TcAppTy function argument) rightType@(TcTyConApp tyCon _ arguments) = do
      right <- withKindArgumentsFor function rightType
      let kindArguments = recordedKindArguments right
      split <- splitKindApplication function right
      pure $ case split of
        Just (rightFunction, rightArgument) -> Just [(function, rightFunction), (argument, rightArgument)]
        Nothing
          | not (null arguments) -> Just [(function, TcTyConApp tyCon kindArguments (init arguments)), (argument, last arguments)]
          | otherwise -> Nothing
    decompose leftType@(TcTyConApp tyCon _ arguments) (TcAppTy function argument) = do
      left <- withKindArgumentsFor function leftType
      let kindArguments = recordedKindArguments left
      split <- splitKindApplication function left
      pure $ case split of
        Just (leftFunction, leftArgument) -> Just [(leftFunction, function), (leftArgument, argument)]
        Nothing
          | not (null arguments) -> Just [(TcTyConApp tyCon kindArguments (init arguments), function), (last arguments, argument)]
          | otherwise -> Nothing
    -- A type abstraction can have one more kind argument to split. With @w
    -- :: forall j k. j -> k -> Type@, the equality @w \@j0 \@k0 ~ T \@j \@k@
    -- gives @w \@j0 ~ (forall k. T \@j \@k)@, and that gives @w@.
    decompose (TcAppTy function argument) right@TcForAllTy {} = do
      split <- splitKindApplication function right
      pure ((\(rightFunction, rightArgument) -> [(function, rightFunction), (argument, rightArgument)]) <$> split)
    decompose left@TcForAllTy {} (TcAppTy function argument) = do
      split <- splitKindApplication function left
      pure ((\(leftFunction, leftArgument) -> [(leftFunction, function), (leftArgument, argument)]) <$> split)
    decompose (TcAppTy leftFunction leftArgument) (TcAppTy rightFunction rightArgument) =
      pure (Just [(leftFunction, rightFunction), (leftArgument, rightArgument)])
    -- Two polymorphic types are equal up to the names of their bound
    -- variables, and two qualified types when their predicates are equal
    -- one by one.
    decompose (TcForAllTy leftVariable leftBody) (TcForAllTy rightVariable rightBody) =
      pure (Just [(leftBody, applySubst (Map.singleton (tvUnique rightVariable) (TcTyVar leftVariable)) rightBody)])
    decompose (TcQualTy leftPredicates leftBody) (TcQualTy rightPredicates rightBody)
      | length leftPredicates == length rightPredicates =
          pure ((<> [(leftBody, rightBody)]) . concat <$> sequence (zipWith predicateArgumentPairs leftPredicates rightPredicates))
    decompose _ _ = pure Nothing

recordedKindArguments :: TcType -> [TcType]
recordedKindArguments ty =
  case ty of
    TcTyConApp _ kindArguments _ -> kindArguments
    _ -> []

-- | Give an application of a type constructor its kind arguments, when the
-- function on the other side takes kind arguments. With @p :: forall j k.
-- j -> k -> Type@, the equality @p \@j \@k a b ~ (c :~~: d)@ gives @p ~
-- (:~~:)@ only after the splits of @\@j@ and @\@k@. The visible arguments
-- give the kind arguments, thus an application does not record them. The
-- first split removes a visible argument, thus the kind arguments must be
-- there before it.
withKindArgumentsFor :: TcType -> TcType -> TcM TcType
withKindArgumentsFor function application =
  case application of
    TcTyConApp tyCon [] arguments@(_ : _) -> do
      headKind <- tcTypeKind (fst (collectTypeApplications function)) >>= zonkKind
      found <- case headKind of
        TcForAllTy {} -> lookupTyConByIdentity tyCon
        _ -> pure Nothing
      case found of
        Just info | hasInvisibleKindVariable (tciKindScheme info) -> do
          (kinded, kind) <- kindedTyConUse info
          unifyArgumentKinds kind arguments
          pure (TcTyConApp tyCon (recordedKindArguments kinded) arguments)
        _ -> pure application
    _ -> pure application
  where
    unifyArgumentKinds kind arguments =
      case (kind, arguments) of
        (TcFunTy formal result, argument : rest) -> do
          tcTypeKind argument >>= unifyKinds formal
          unifyArgumentKinds result rest
        _ -> pure ()

-- | Split a kind argument from an application of a type constructor, when
-- the function on the other side takes a kind argument. In @w0 \@k0 a0 ~
-- HetEqual \@ka \@kb a b@ with @w0 :: forall k. k -> Type@, the parts of
-- @w0 \@k0 ~ HetEqual \@ka \@kb a@ are the abstraction @HetEqual \@ka a@
-- for @w0@, and @kb@ for @k0@.
splitKindApplication :: TcType -> TcType -> TcM (Maybe (TcType, TcType))
splitKindApplication function application = do
  lookupKind <- getKindLookup
  case splitKindArgument lookupKind application of
    Nothing -> pure Nothing
    Just (abstraction, kindArgument) -> do
      functionKind <- tcTypeKind function >>= zonkKind
      case functionKind of
        TcForAllTy binder _ -> do
          variable <- freshSkolemTvOfKind (tvName binder) (tvKind binder)
          pure (Just (abstraction variable, kindArgument))
        -- An abstraction can take a visible argument before a kind argument.
        TcFunTy domain _ -> do
          variable <- freshSkolemTvOfKind (T.pack "a") domain
          pure (Just (abstraction variable, kindArgument))
        _ -> pure Nothing

-- | The equalities that 'decomposeNominalEquality' gives, each with its
-- proof from the proof of the whole equality.
--
-- The projection numbers the arguments from the last one, as 'NthCo' does.
-- A split of an application @f a ~ g b@ gives the function and the
-- argument, not the constructor arguments. 'NthCo' numbers the arguments of
-- the outer constructor, so these parts come from 'projectApplication'.
projectNominalEquality :: (TcType -> TcType -> Bool) -> TcType -> TcType -> Coercion -> TcM (Maybe [(TcType, TcType, Coercion)])
projectNominalEquality equalKinds left right proof = do
  children <- decomposeNominalEquality left right
  split <- isApplicationSplit left right
  case children of
    Nothing -> pure Nothing
    Just [functions, arguments]
      | split -> Just . map (\(childLeft, childRight, project) -> (childLeft, childRight, project proof)) <$> projectApplication equalKinds functions arguments
    Just pairs ->
      pure (Just [(childLeft, childRight, NthCo index proof) | (index, (childLeft, childRight)) <- zip [0 ..] (reverse pairs)])

-- | The equalities that @f a ~ g b@ proves, each with the projection of its
-- proof. The arguments are the pairs of the functions and of the arguments.
--
-- A given @f a ~ T b c@ from a GADT match proves @f ~ T b@ and @a ~ c@. The
-- arguments can have different kinds, as @a :: k@ and @c :: Type@. The split
-- then also proves @k ~ Type@.
--
-- The caller can have types that are equal only up to their kinds. With the
-- given @t ~ '[] \@a@, it has @Sing \@[b] t@ for the type @Sing \@[b]
-- ('[] \@b)@. The kind of @t@ is @[a]@, thus the application is ill-kinded,
-- and it proves nothing about @a@ and @b@. The function part is then missing.
--
-- The first argument tells whether the givens make two kinds equal. With the
-- given @k2 ~ k1@, the application @g a@ of @g :: k2 -> Type@ to @a :: k1@ is
-- well-kinded.
projectApplication :: (TcType -> TcType -> Bool) -> (TcType, TcType) -> (TcType, TcType) -> TcM [(TcType, TcType, Coercion -> Coercion)]
projectApplication equalKinds (leftFunction, rightFunction) (leftArgument, rightArgument) = do
  leftKind <- tcTypeKind leftArgument >>= zonkType
  rightKind <- tcTypeKind rightArgument >>= zonkType
  leftTakes <- takesKind leftFunction leftKind
  rightTakes <- takesKind rightFunction rightKind
  let sameKind = sameType leftKind rightKind
  pure
    ( [(leftFunction, rightFunction, LeftCo) | sameKind || (leftTakes && rightTakes)]
        <> [(leftArgument, rightArgument, RightCo)]
        <> [(leftKind, rightKind, KindCo . RightCo) | not sameKind, leftTakes, rightTakes]
    )
  where
    takesKind function argumentKind = do
      functionKind <- tcTypeKind function >>= zonkType
      pure $ case functionKind of
        TcFunTy domain _ -> sameType domain argumentKind || equalKinds domain argumentKind
        _ -> False

-- | The type equalities that make two predicates equal. A quantified
-- predicate binds variables, so it must be the same predicate already.
predicateArgumentPairs :: Pred -> Pred -> Maybe [(TcType, TcType)]
predicateArgumentPairs left right =
  case (left, right) of
    (ClassPred leftClass leftArguments, ClassPred rightClass rightArguments)
      | leftClass == rightClass,
        length leftArguments == length rightArguments ->
          Just (zip leftArguments rightArguments)
    (EqPred leftLeft leftRight, EqPred rightLeft rightRight) -> Just [(leftLeft, rightLeft), (leftRight, rightRight)]
    (IParamPred leftName leftPayload, IParamPred rightName rightPayload)
      | leftName == rightName -> Just [(leftPayload, rightPayload)]
    (IrredPred leftConstraint, IrredPred rightConstraint) -> Just [(leftConstraint, rightConstraint)]
    _
      | samePred left right -> Just []
      | otherwise -> Nothing

