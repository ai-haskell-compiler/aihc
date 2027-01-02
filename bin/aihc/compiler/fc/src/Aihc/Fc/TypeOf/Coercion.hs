-- | The types at the ends of a coercion.
module Aihc.Fc.TypeOf.Coercion
  ( coercionEndpoints,
    coercionTarget,
    projectNominalArgument,
    applyRepresentationalAxiom,
    matchRepresentationalAxiom,
  )
where

import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf.Env (TypeEnv (..), extendBinder)
import Aihc.Fc.TypeOf.Head (headerKindArrows, projectApplication)
import Aihc.Fc.TypeOf.Reduce (matchAxiomTypes, matchBinderKinds, reduceType, repOf, typeOf, typesEqual)
import Aihc.Fc.TypeOf.Substitute (substTypes)
import Control.Applicative ((<|>))
import Data.Map.Strict qualified as Map

coercionEndpoints :: TypeEnv -> Coercion -> Maybe (Type, Type)
coercionEndpoints env coercion =
  case coercion of
    -- The type of the variable reduces first, as in the lint. A match on a
    -- GADT constructor binds @co : F a ~ (x ': xs)@ with a family on one
    -- side, and a projection of its arguments needs the reduct of @F a@.
    CoVar name ->
      case reduceType env <$> Map.lookup name (teBinders env) of
        Just (TyEq left right) -> Just (left, right)
        _ -> Nothing
    CoRefl ty -> Just (ty, ty)
    CoSym inner -> swap <$> coercionEndpoints env inner
    CoTrans first second -> do
      (left, middle) <- coercionEndpoints env first
      (middle', right) <- coercionEndpoints env second
      if typesEqual env middle middle' then Just (left, right) else Nothing
    CoApp function argument -> do
      (leftFunction, rightFunction) <- coercionEndpoints env function
      (leftArgument, rightArgument) <- coercionEndpoints env argument
      pure (TyApp leftFunction leftArgument, TyApp rightFunction rightArgument)
    CoNth index proof -> do
      endpoints <- coercionEndpoints env proof
      projectNominalArgument env index endpoints
    CoLeft proof -> fst <$> (projectApplication env =<< coercionEndpoints env proof)
    CoRight proof -> snd <$> (projectApplication env =<< coercionEndpoints env proof)
    CoKind proof -> do
      (left, right) <- coercionEndpoints env proof
      (,) <$> typeOf env left <*> typeOf env right
    CoFun domain range -> do
      (leftDomain, rightDomain) <- coercionEndpoints env domain
      (leftRange, rightRange) <- coercionEndpoints env range
      left <- TyFun <$> repOf env leftDomain <*> repOf env leftRange <*> pure leftDomain <*> pure leftRange
      right <- TyFun <$> repOf env rightDomain <*> repOf env rightRange <*> pure rightDomain <*> pure rightRange
      pure (left, right)
    -- The body can use the bound variable. For example, a function
    -- coercion in the body needs the kind of the variable for the
    -- representations of its sides. Thus, the variable is in scope, as
    -- in the lint.
    CoForAll binder body -> do
      (left, right) <- coercionEndpoints (extendBinder env binder) body
      pure (TyForAll binder left, TyForAll binder right)
    CoTyConApp name arguments -> do
      endpoints <- traverse (coercionEndpoints env) arguments
      pure (foldl TyApp (TyCon name) (map fst endpoints), foldl TyApp (TyCon name) (map snd endpoints))
    CoAxiom name arguments -> do
      declaration <- Map.lookup name (teAxioms env)
      if length arguments /= length (axiomBinders declaration)
        then Nothing
        else
          let substitution = Map.fromList (zip (map binderName (axiomBinders declaration)) arguments)
           in Just (substTypes substitution (axiomLeft declaration), substTypes substitution (axiomRight declaration))
  where
    swap (left, right) = (right, left)

-- | The right endpoint of a checked coercion. The result is the second
-- endpoint of 'coercionEndpoints'.
--
-- A composition needs only the target of its last part. The function does
-- not compare the middle types, because the lint does that. The type of a
-- nested case is the type of its innermost alternative. Thus each level
-- asks for the target of the same cast. In @recover-rtti@, the cast of a
-- match with 62 levels has a large proof, and the comparisons at each level
-- were the largest cost of the GRIN stage.
coercionTarget :: TypeEnv -> Coercion -> Maybe Type
coercionTarget env coercion =
  case coercion of
    CoSym inner -> coercionSource env inner
    CoTrans _ second -> coercionTarget env second
    CoApp function argument -> TyApp <$> coercionTarget env function <*> coercionTarget env argument
    CoTyConApp name arguments -> foldl TyApp (TyCon name) <$> traverse (coercionTarget env) arguments
    _ -> snd <$> coercionEndpoints env coercion

-- | The left endpoint of a checked coercion. See 'coercionTarget'.
coercionSource :: TypeEnv -> Coercion -> Maybe Type
coercionSource env coercion =
  case coercion of
    CoSym inner -> coercionTarget env inner
    CoTrans first _ -> coercionSource env first
    CoApp function argument -> TyApp <$> coercionSource env function <*> coercionSource env argument
    CoTyConApp name arguments -> foldl TyApp (TyCon name) <$> traverse (coercionSource env) arguments
    _ -> fst <$> coercionEndpoints env coercion

-- | Project equal nominal arguments from the same outer constructor.
-- Zero selects the last argument, after any implicit kind arguments.
--
-- Type equality reduces type family applications (see 'typesEqual'), so a
-- side can be a family application that reduces to a constructor
-- application. The type checker gives @nth 0 (co)@ for
-- @co : Append (x ': xs) r ~ (e ': r')@, because the left side reduces to
-- @x ': Append xs r@. Thus, when the written sides do not project, the
-- reduced sides are projected.
--
-- A side can also be the kind of a type constructor. For @co : Maybe ~ f@,
-- the type checker gives @nth 1 (kind co)@ as the proof of @Type ~ k@, and
-- the kind of @Maybe@ is @forall (a : Type). Type@. Thus such a kind is
-- projected as an arrow (see 'headerKindArrows').
projectNominalArgument :: TypeEnv -> Int -> (Type, Type) -> Maybe (Type, Type)
projectNominalArgument env index (left, right) =
  projectWrittenNominalArgument env index (left, right)
    <|> projectWrittenNominalArgument env index (projectable left, projectable right)
  where
    projectable = headerKindArrows env . reduceType env

projectWrittenNominalArgument :: TypeEnv -> Int -> (Type, Type) -> Maybe (Type, Type)
projectWrittenNominalArgument env index (left, right)
  | index < 0 = Nothing
  | otherwise = case (left, right) of
      (TyFun _ _ leftDomain leftRange, TyFun _ _ rightDomain rightRange) ->
        select [leftDomain, leftRange] [rightDomain, rightRange]
      _ -> case (spine [] left, spine [] right) of
        ((TyCon leftHead, leftArgs), (TyCon rightHead, rightArgs))
          | leftHead == rightHead ->
              -- Only the arguments after those that a family takes are
              -- equal.
              select (extraArguments leftHead leftArgs) (extraArguments leftHead rightArgs)
        _ -> Nothing
  where
    extraArguments = drop . (\name -> Map.findWithDefault 0 name (teFamilies env))
    select leftArgs rightArgs
      | length leftArgs == length rightArgs && index < length leftArgs =
          Just (reverse leftArgs !! index, reverse rightArgs !! index)
      | otherwise = Nothing
    spine args (TyApp function argument) = spine (argument : args) function
    spine args headType = (headType, args)

applyRepresentationalAxiom :: TypeEnv -> AxiomDecl -> Type -> Maybe Type
applyRepresentationalAxiom env declaration source =
  snd <$> matchRepresentationalAxiom env declaration source

-- | Match the left-hand side of a representational axiom against a type.
-- Returns the arguments that instantiate the axiom binders, in binder
-- order, and the right-hand side under them. The arguments are what a
-- @CoAxiom@ that unfolds this type needs, so a caller that has to name
-- the coercion, and not only the type it reveals, uses this.
matchRepresentationalAxiom :: TypeEnv -> AxiomDecl -> Type -> Maybe ([Type], Type)
matchRepresentationalAxiom env declaration source
  | axiomRole declaration /= Representational = Nothing
  | otherwise = do
      substitution <- matchAxiomTypes env (Map.fromList [(binderName binder, Nothing) | binder <- axiomBinders declaration]) (reduceType env (axiomLeft declaration)) (reduceType env source)
      resolved <- sequenceA =<< matchBinderKinds env (axiomBinders declaration) substitution
      arguments <- traverse (\binder -> Map.lookup (binderName binder) resolved) (axiomBinders declaration)
      pure (arguments, substTypes resolved (axiomRight declaration))
