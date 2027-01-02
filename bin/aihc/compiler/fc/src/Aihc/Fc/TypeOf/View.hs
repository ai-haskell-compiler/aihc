-- | The parts of a type after its reduction.
module Aihc.Fc.TypeOf.View
  ( viewForAll,
    viewExists,
    viewFun,
    reducedTypeHead,
    foreignTypeBody,
    foreignArgumentTypes,
    viewForAllUnreduced,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf.Env (TypeEnv (..), typeHead)
import Aihc.Fc.TypeOf.Head (headCanReduce)
import Aihc.Fc.TypeOf.Reduce (reduceType)

viewForAll :: TypeEnv -> Type -> Maybe (Binder, Type)
viewForAll env ty =
  case ty of
    TyForAll {} -> view
    _
      | headCanReduce env ty -> view
      | otherwise -> Nothing
  where
    view =
      case reduceType env ty of
        TyForAll binder body -> Just (binder, body)
        _ -> Nothing

-- | The binder and the body of an existential type, under synonyms and
-- type family applications.
viewExists :: TypeEnv -> Type -> Maybe (Binder, Type)
viewExists env ty =
  case ty of
    TyExists binder body -> Just (binder, body)
    _
      | headCanReduce env ty ->
          case reduceType env ty of
            TyExists binder body -> Just (binder, body)
            _ -> Nothing
      | otherwise -> Nothing

viewFun :: TypeEnv -> Type -> Maybe (Type, Type, Type, Type)
viewFun env ty =
  case ty of
    -- A function type keeps the form of its representations, so a pass
    -- that copies them does not expand their synonyms.
    TyFun r1 r2 argument result -> Just (r1, r2, argument, result)
    _
      | headCanReduce env ty -> case reduceType env ty of
          TyFun r1 r2 argument result -> Just (r1, r2, argument, result)
          _ -> Nothing
      | otherwise -> Nothing

-- | The head of a type after its reduction. The type is reduced only when
-- the reduction can change the head.
reducedTypeHead :: TypeEnv -> Type -> Maybe Name
reducedTypeHead env ty
  | headCanReduce env ty = typeHead (reduceType env ty)
  | otherwise = typeHead ty

-- | The type after the leading binders of a foreign type.
foreignTypeBody :: TypeEnv -> Type -> Type
foreignTypeBody env ty =
  case viewForAll env ty of
    Just (_, body) -> foreignTypeBody env body
    Nothing -> ty

-- | The argument types of a foreign type after its binders, one for each arrow.
foreignArgumentTypes :: TypeEnv -> Type -> [Type]
foreignArgumentTypes env ty =
  case viewFun env ty of
    Just (_, _, argument, result) -> argument : foreignArgumentTypes env result
    Nothing -> []

-- | 'viewForAll' that reduces a type only when it is not a quantified type
-- already.
viewForAllUnreduced :: TypeEnv -> Type -> Maybe (Binder, Type)
viewForAllUnreduced env ty =
  case ty of
    TyForAll binder body -> Just (binder, body)
    _ -> viewForAll env ty
