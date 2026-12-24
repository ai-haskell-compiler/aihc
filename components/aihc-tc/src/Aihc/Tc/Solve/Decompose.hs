-- | Structural rules for nominal equality.
module Aihc.Tc.Solve.Decompose
  ( decomposeNominalEquality,
    isApplicationSplit,
    projectNominalEquality,
    predicateArgumentPairs,
  )
where

import Aihc.Tc.Evidence (Coercion (..))
import Aihc.Tc.Kind (tcTypeKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, unsaturateFamilyApplication)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Data.Map.Strict qualified as Map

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
    decompose (TcAppTy function argument) (TcTyConApp tyCon kindArguments arguments)
      | not (null arguments) =
          pure (Just [(function, TcTyConApp tyCon kindArguments (init arguments)), (argument, last arguments)])
    decompose (TcTyConApp tyCon kindArguments arguments) (TcAppTy function argument)
      | not (null arguments) =
          pure (Just [(TcTyConApp tyCon kindArguments (init arguments), function), (last arguments, argument)])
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

-- | The equalities that 'decomposeNominalEquality' gives, each with its
-- proof from the proof of the whole equality.
--
-- The projection numbers the arguments from the last one, as 'NthCo' does.
-- A split of an application @f a ~ g b@ gives the function and the
-- argument, not the constructor arguments. 'NthCo' numbers the arguments of
-- the outer constructor, so these parts use 'LeftCo' and 'RightCo'. The
-- function part is sound only when the two arguments have one kind.
projectNominalEquality :: TcType -> TcType -> Coercion -> TcM (Maybe [(TcType, TcType, Coercion)])
projectNominalEquality left right proof = do
  children <- decomposeNominalEquality left right
  split <- isApplicationSplit left right
  case children of
    Nothing -> pure Nothing
    Just [(leftFunction, rightFunction), (leftArgument, rightArgument)]
      | split -> do
          leftKind <- tcTypeKind leftArgument >>= zonkType
          rightKind <- tcTypeKind rightArgument >>= zonkType
          pure . Just $
            [(leftFunction, rightFunction, LeftCo proof) | sameType leftKind rightKind]
              <> [(leftArgument, rightArgument, RightCo proof)]
    Just pairs ->
      pure (Just [(childLeft, childRight, NthCo index proof) | (index, (childLeft, childRight)) <- zip [0 ..] (reverse pairs)])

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

