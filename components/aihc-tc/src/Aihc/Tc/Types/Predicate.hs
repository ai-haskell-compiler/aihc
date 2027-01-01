{-# LANGUAGE OverloadedStrings #-}

-- | The conversion of a constraint type to predicates.
module Aihc.Tc.Types.Predicate
  ( isEqualityPred,
    isNontrivialEqualityPred,
    constraintTypeToPreds,
    flattenConstraintType,
    isConstraintTupleTyCon,
    constraintTypeToPred,
    isEqualityTyCon,
    implicitParamClassPred,
    classPredOrImplicitParam,
    isImplicitParamClass,
  )
where

import Aihc.Tc.Types.Application (collectForAllTypes, collectTypeApplications)
import Aihc.Tc.Types.Core (Pred (..), TcType (..), TyCon (..), TyLit (..), mkTyConWithOrigin, tyConModuleName, tyConPackageId)
import Aihc.Tc.Types.Kind (TcKinds (..))
import Data.Maybe (fromMaybe)

-- | Whether a predicate is an equality. Only a given equality can prove that
-- two types that do not unify are equal.
isEqualityPred :: Pred -> Bool
isEqualityPred predicate =
  case predicate of
    EqPred {} -> True
    _ -> False

-- | Whether a given is an equality that proves something. An equality of a
-- type with itself gives no equality.
isNontrivialEqualityPred :: Pred -> Bool
isNontrivialEqualityPred predicate =
  case predicate of
    EqPred left right -> left /= right
    _ -> False

-- | The predicates of a constraint-kinded type. A constraint tuple, as a
-- constraint synonym such as @type C a = (Eq a, Show a)@ expands to,
-- gives the predicates of its components, and the empty constraint tuple
-- @()@ gives none. A quantified constraint gives one predicate for each
-- component of its conclusion: @forall a. C a => (D a, E a)@ gives two,
-- and a quantified constraint with the conclusion @()@ is always true and
-- gives none. Any other constraint gives one predicate.
constraintTypeToPreds :: TcKinds -> TcType -> Maybe [Pred]
constraintTypeToPreds kinds ty =
  case ty of
    TcTyCon tyCon components
      | isConstraintTupleTyCon kinds tyCon ->
          concat <$> mapM (constraintTypeToPreds kinds) components
    _ -> case collectForAllTypes ty of
      (variables, TcQualTy antecedents consequentType) -> quantified variables antecedents consequentType
      (variables@(_ : _), body) -> quantified variables [] body
      ([], _) -> pure <$> atomicConstraintTypeToPred kinds ty
  where
    quantified variables antecedents consequentType =
      map (QuantifiedPred variables antecedents)
        <$> mapM (atomicConstraintTypeToPred kinds) (flattenConstraintType kinds consequentType)

-- | The components of a constraint-kinded type: those of a constraint
-- tuple, recursively, and none for the empty constraint tuple.
flattenConstraintType :: TcKinds -> TcType -> [TcType]
flattenConstraintType kinds ty =
  case ty of
    TcTyCon tyCon components
      | isConstraintTupleTyCon kinds tyCon ->
          concatMap (flattenConstraintType kinds) components
    _ -> [ty]

-- | Whether a type constructor is a constraint tuple of its arity.
isConstraintTupleTyCon :: TcKinds -> TyCon -> Bool
isConstraintTupleTyCon kinds tyCon =
  tyCon == kindsConstraintTupleTyCon kinds (tyConArity tyCon)

-- | Convert a constraint-kinded type to a predicate.
constraintTypeToPred :: TcKinds -> TcType -> Maybe Pred
constraintTypeToPred kinds ty =
  case collectForAllTypes ty of
    (variables, TcQualTy antecedents consequentType) -> do
      consequent <- atomicConstraintTypeToPred kinds consequentType
      pure (QuantifiedPred variables antecedents consequent)
    (variables@(_ : _), body) -> QuantifiedPred variables [] <$> atomicConstraintTypeToPred kinds body
    ([], body) -> atomicConstraintTypeToPred kinds body

atomicConstraintTypeToPred :: TcKinds -> TcType -> Maybe Pred
atomicConstraintTypeToPred kinds ty =
  case collectTypeApplications ty of
    (TcTyCon tyCon headArgs, arguments)
      | isEqualityTyCon kinds tyCon,
        [left, right] <- headArgs <> arguments ->
          Just (EqPred left right)
    (TcTyCon tyCon headArgs, arguments) ->
      Just (classPredOrImplicitParam kinds tyCon (headArgs <> arguments))
    (TcTyVar {}, _) -> Just (IrredPred ty)
    _ -> Nothing

-- | Whether a type constructor is the nominal equality constraint @~@.
--
-- A source module may declare a class of that name -- @class a ~ b@ is
-- accepted with TypeOperators -- and such a class imposes no equality, so
-- this compares identities rather than names.
isEqualityTyCon :: TcKinds -> TyCon -> Bool
isEqualityTyCon kinds tyCon =
  tyCon == kindsEqualityTyCon kinds
    || tyCon == mkTyConWithOrigin (tyConPackageId equality) (tyConModuleName equality) "~~" 2
  where
    equality = kindsEqualityTyCon kinds

-- | The implicit parameter that a class constraint is, if it is one.
--
-- The implicit parameter @?x :: a@ and the class constraint @IP "x" a@
-- are the same constraint, as in GHC. The type checker keeps each one with
-- a known name as 'IParamPred', so that both find the same bindings. An
-- @IP n a@ with a name that is not a literal stays a class constraint.
implicitParamClassPred :: TcKinds -> TyCon -> [TcType] -> Maybe Pred
implicitParamClassPred kinds tyCon arguments
  | tyCon == kindsImplicitParamClass kinds,
    [TcTyLit (TyLitSymbol name), payload] <- arguments =
      Just (IParamPred ("?" <> name) payload)
  | otherwise = Nothing

-- | A class constraint, or the implicit parameter that it is.
classPredOrImplicitParam :: TcKinds -> TyCon -> [TcType] -> Pred
classPredOrImplicitParam kinds tyCon arguments =
  fromMaybe (ClassPred tyCon arguments) (implicitParamClassPred kinds tyCon arguments)

-- | Whether a type constructor is the class @IP@ of implicit parameters.
isImplicitParamClass :: TcKinds -> TyCon -> Bool
isImplicitParamClass kinds tyCon = tyCon == kindsImplicitParamClass kinds
