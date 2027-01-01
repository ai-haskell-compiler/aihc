
-- | The comparison of types that does not look at the names of bound
-- variables, and the shapes that serve as keys.
module Aihc.Tc.Types.Equality
  ( PredShape,
    KindedShape (..),
    predShape,
    sameType,
    samePred,
    equalPred,
    equalType,
  )
where

import Aihc.Tc.Types.Core
  ( Pred (..),
    TcType (..),
    TyCon (..),
    TyLit (..),
    TyVarId (..),
    Unique (..),
    pairedKindArguments,
    sameObject,
    sameTyVar,
    tcTypeFormIndex,
    tyConKeepsKindArguments,
    tyVarIdentity,
  )
import Data.Text (Text)

-- | A type with the kinds of its variables left out: what the solver means
-- by one type. Two types of one shape are the same type however their
-- variable occurrences are kinded, so a shape is the key to use where types
-- are matched against one another. 'Eq' on 'TcType' is finer: it tells two
-- differently kinded occurrences of a variable apart.
data TypeShape
  = ShapeTyVar !Unique !Text
  | ShapeMetaTv !Unique
  | ShapeTyCon !TyCon ![TypeShape]
  | ShapeArrowTy
  | ShapeFunTy !TypeShape !TypeShape
  | ShapeForAllTy !Unique !Text !TypeShape
  | ShapeQualTy ![PredShape] !TypeShape
  | ShapeAppTy !TypeShape !TypeShape
  | ShapeTyLit !TyLit
  deriving (Eq, Ord, Show)

-- | A predicate with the kinds of its variables left out.
data PredShape
  = ShapeClassPred !TyCon ![TypeShape]
  | ShapeEqPred !TypeShape !TypeShape
  | ShapeQuantifiedPred ![(Unique, Text)] ![PredShape] !PredShape
  | ShapeIParamPred !Text !TypeShape
  | ShapeIrredPred !TypeShape
  deriving (Eq, Ord, Show)

typeShape :: TcType -> TypeShape
typeShape ty =
  case ty of
    TcTyVar tyVar -> ShapeTyVar (tvUnique tyVar) (tvName tyVar)
    TcMetaTv unique -> ShapeMetaTv unique
    TcTyCon tyCon arguments -> ShapeTyCon tyCon (map typeShape arguments)
    -- A shape leaves out kinds, and the kind arguments are kinds.
    TcKindedTyCon tyCon _ -> ShapeTyCon tyCon []
    TcArrowTy -> ShapeArrowTy
    TcFunTy argument result -> ShapeFunTy (typeShape argument) (typeShape result)
    TcForAllTy tyVar body -> ShapeForAllTy (tvUnique tyVar) (tvName tyVar) (typeShape body)
    TcQualTy predicates body -> ShapeQualTy (map predShape predicates) (typeShape body)
    TcAppTy function argument -> ShapeAppTy (typeShape function) (typeShape argument)
    TcTyLit literal -> ShapeTyLit literal

-- | A type as a key that leaves out the kinds of its variables, but keeps
-- the kind arguments of the applications that keep them (see
-- 'tyConKeepsKindArguments'). Two applications of a promoted constructor
-- can differ only in their kind arguments, as @'Custom \@t s@ and
-- @'Custom \@'Request s@. A proof that takes them as one type is
-- ill-kinded. The arguments of another application give its kinds, thus the
-- key leaves out its kind arguments. No argument gives the kind of a
-- constructor with the arity 0, as @'[] \@x@ and @'[] \@y@.
--
-- A comparison reads the two types and allocates nothing for almost all
-- forms. The types of one proof share many parts, and the comparison of a
-- shared part compares two pointers. See 'sameObject'.
newtype KindedShape = KindedShape TcType
  deriving (Show)

instance Eq KindedShape where
  left == right = compare left right == EQ

instance Ord KindedShape where
  compare (KindedShape left) (KindedShape right) = compareKindedShape left right

compareKindedShape :: TcType -> TcType -> Ordering
compareKindedShape left right =
  case (left, right) of
    _ | sameObject left right -> EQ
    _
      | kindedShapeFormIndex left /= kindedShapeFormIndex right ->
          compare (kindedShapeFormIndex left) (kindedShapeFormIndex right)
    (TcTyVar leftVariable, TcTyVar rightVariable) -> compareVariables leftVariable rightVariable
    (TcMetaTv leftUnique, TcMetaTv rightUnique) -> compare leftUnique rightUnique
    (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments) ->
      compare leftTyCon rightTyCon
        <> compareKindedShapes leftArguments rightArguments
        <> (if keepsKindArguments left then compareKindedShapes leftKinds rightKinds else EQ)
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      compareKindedShape leftArgument rightArgument <> compareKindedShape leftResult rightResult
    (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
      compareVariables leftVariable rightVariable <> compareKindedShape leftBody rightBody
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      compareKindedShape leftFunction rightFunction <> compareKindedShape leftArgument rightArgument
    _ -> compare (typeShape left) (typeShape right)
  where
    compareVariables leftVariable rightVariable =
      compare (tvUnique leftVariable) (tvUnique rightVariable) <> compare (tvName leftVariable) (tvName rightVariable)

compareKindedShapes :: [TcType] -> [TcType] -> Ordering
compareKindedShapes left right =
  case (left, right) of
    ([], []) -> EQ
    ([], _) -> LT
    (_, []) -> GT
    (leftFirst : leftRest, rightFirst : rightRest) ->
      compareKindedShape leftFirst rightFirst <> compareKindedShapes leftRest rightRest

-- | The position of the form of a type in the order of 'KindedShape'. An
-- application that keeps its kind arguments is last.
kindedShapeFormIndex :: TcType -> Int
kindedShapeFormIndex ty
  | keepsKindArguments ty = 9
  | TcKindedTyCon {} <- ty = 2
  | otherwise = tcTypeFormIndex ty

-- | Whether 'KindedShape' keeps the kind arguments of a type.
keepsKindArguments :: TcType -> Bool
keepsKindArguments ty =
  case ty of
    TcTyConApp tyCon (_ : _) _ -> tyConKeepsKindArguments tyCon || tyConArity tyCon == 0
    _ -> False

predShape :: Pred -> PredShape
predShape predicate =
  case predicate of
    ClassPred tyCon arguments -> ShapeClassPred tyCon (map typeShape arguments)
    EqPred left right -> ShapeEqPred (typeShape left) (typeShape right)
    QuantifiedPred variables antecedents consequent ->
      ShapeQuantifiedPred (map tyVarIdentity variables) (map predShape antecedents) (predShape consequent)
    IParamPred name payload -> ShapeIParamPred name (typeShape payload)
    IrredPred constraint -> ShapeIrredPred (typeShape constraint)

-- | Whether two types are one type, whatever kinds their variable
-- occurrences carry.
--
-- Two applications of one type constructor that both have kind arguments
-- must also have the same kind arguments.
sameType :: TcType -> TcType -> Bool
sameType left right =
  sameObject left right || (sameTypeShape left right && sameKindArguments left right)

-- | Whether two types have one 'typeShape'. The walk allocates nothing.
sameTypeShape :: TcType -> TcType -> Bool
sameTypeShape left right =
  sameObject left right
    || case (left, right) of
      (TcTyVar leftVariable, TcTyVar rightVariable) -> sameTyVar leftVariable rightVariable
      (TcMetaTv leftUnique, TcMetaTv rightUnique) -> leftUnique == rightUnique
      (TcTyConApp leftTyCon _ leftArguments, TcTyConApp rightTyCon _ rightArguments) ->
        leftTyCon == rightTyCon && sameTypeShapes leftArguments rightArguments
      (TcArrowTy, TcArrowTy) -> True
      (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
        sameTypeShape leftArgument rightArgument && sameTypeShape leftResult rightResult
      (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
        sameTyVar leftVariable rightVariable && sameTypeShape leftBody rightBody
      (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
        map predShape leftPredicates == map predShape rightPredicates && sameTypeShape leftBody rightBody
      (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
        sameTypeShape leftFunction rightFunction && sameTypeShape leftArgument rightArgument
      (TcTyLit leftLiteral, TcTyLit rightLiteral) -> leftLiteral == rightLiteral
      _ -> False

sameTypeShapes :: [TcType] -> [TcType] -> Bool
sameTypeShapes left right =
  case (left, right) of
    ([], []) -> True
    (leftFirst : leftRest, rightFirst : rightRest) ->
      sameTypeShape leftFirst rightFirst && sameTypeShapes leftRest rightRest
    _ -> False

-- | Whether the kind arguments of two types with the same shape agree
-- where both types have them. The walk allocates nothing.
sameKindArguments :: TcType -> TcType -> Bool
sameKindArguments left right =
  case (left, right) of
    -- A bare constructor can have kind arguments when its applications do
    -- not keep them ('tyConKeepsKindArguments'), as the wired @'[]@. The
    -- kind arguments are then the only difference between @'[] \@Type@ and
    -- @'[] \@Bool@, which have different kinds.
    (TcTyConApp _ leftKinds leftArguments, TcTyConApp _ rightKinds rightArguments) ->
      all (uncurry sameType) (pairedKindArguments leftKinds rightKinds)
        && and (zipWith sameKindArguments leftArguments rightArguments)
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      sameKindArguments leftArgument rightArgument && sameKindArguments leftResult rightResult
    (TcForAllTy _ leftBody, TcForAllTy _ rightBody) -> sameKindArguments leftBody rightBody
    (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
      and (zipWith samePredKindArguments leftPredicates rightPredicates) && sameKindArguments leftBody rightBody
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      sameKindArguments leftFunction rightFunction && sameKindArguments leftArgument rightArgument
    _ -> True

samePredKindArguments :: Pred -> Pred -> Bool
samePredKindArguments left right =
  case (left, right) of
    (ClassPredApp _ leftKinds leftArguments, ClassPredApp _ rightKinds rightArguments) ->
      all (uncurry sameType) (pairedKindArguments leftKinds rightKinds)
        && and (zipWith sameKindArguments leftArguments rightArguments)
    (EqPred leftLeft leftRight, EqPred rightLeft rightRight) ->
      sameKindArguments leftLeft rightLeft && sameKindArguments leftRight rightRight
    (QuantifiedPred _ leftAntecedents leftConsequent, QuantifiedPred _ rightAntecedents rightConsequent) ->
      and (zipWith samePredKindArguments leftAntecedents rightAntecedents) && samePredKindArguments leftConsequent rightConsequent
    (IParamPred _ leftPayload, IParamPred _ rightPayload) -> sameKindArguments leftPayload rightPayload
    (IrredPred leftConstraint, IrredPred rightConstraint) -> sameKindArguments leftConstraint rightConstraint
    _ -> True

-- | Whether two predicates are one predicate, whatever kinds their
-- variable occurrences carry.
samePred :: Pred -> Pred -> Bool
samePred left right = predShape left == predShape right && samePredKindArguments left right

-- | Equality of predicates that also compares the kind arguments when both
-- sides have them. The 'Eq' instance ignores the kind arguments of
-- applications, thus it takes @C ('Just \@Bool x)@ and
-- @C ('Just \@Type x)@ as one predicate. The relation is not transitive,
-- thus a table uses 'Exact'.
equalPred :: Pred -> Pred -> Bool
equalPred left right = left == right && samePredKindArguments left right

-- | 'equalPred' for types.
equalType :: TcType -> TcType -> Bool
equalType left right = left == right && sameKindArguments left right
