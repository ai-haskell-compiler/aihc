
-- | The parts of an application, of a function type, and of a quantified
-- type.
module Aihc.Tc.Types.Application
  ( isPolyType,
    isSigmaType,
    collectForAllTypes,
    splitFunctionType,
    headTyCon,
    collectTypeApplications,
    canonicalApplications,
  )
where

import Aihc.Tc.Types.Core (TcType (..), TyCon (..), TyVarId (..), tyConKeepsKindArguments)

-- | Whether a type is a polytype: a leading quantifier or context. A
-- meta-variable never stands for a polytype, so an argument of such a
-- type is checked against it rather than inferred. A quantifier nested
-- under an arrow or a constructor does not make a type a polytype.
isPolyType :: TcType -> Bool
isPolyType TcForAllTy {} = True
isPolyType TcQualTy {} = True
isPolyType _ = False

-- | Whether a type has an outer quantifier or an outer context.
isSigmaType :: TcType -> Bool
isSigmaType ty =
  case ty of
    TcForAllTy {} -> True
    TcQualTy {} -> True
    _ -> False

-- | The outer quantified variables of a type, and the type below them.
collectForAllTypes :: TcType -> ([TyVarId], TcType)
collectForAllTypes (TcForAllTy variable body) =
  let (variables, result) = collectForAllTypes body
   in (variable : variables, result)
collectForAllTypes ty = ([], ty)

-- | The argument types and the result type of a function type. The outer
-- quantifiers are not in the result.
splitFunctionType :: TcType -> ([TcType], TcType)
splitFunctionType ty =
  case ty of
    TcForAllTy _ body -> splitFunctionType body
    TcFunTy argument result ->
      let (arguments, finalResult) = splitFunctionType result
       in (argument : arguments, finalResult)
    _ -> ([], ty)

-- | The type constructor at the head of a type, if the type has one.
headTyCon :: TcType -> Maybe TyCon
headTyCon ty =
  case ty of
    TcTyCon tyCon _ -> Just tyCon
    TcKindedTyCon tyCon _ -> Just tyCon
    TcAppTy function _ -> headTyCon function
    _ -> Nothing

collectTypeApplications :: TcType -> (TcType, [TcType])
collectTypeApplications ty =
  case ty of
    TcAppTy function argument ->
      let (headType, arguments) = collectTypeApplications function
       in (headType, arguments <> [argument])
    _ -> (ty, [])

-- | One spelling of a type. A poly-kinded constructor that a use site
-- applied to its kinds heads an application spine (@Product \@k f g@), and
-- another use can write the same type as a constructor application without
-- its kinds (@Product f g@). Both become the constructor application. The
-- kind arguments stay, because the arguments do not always give them.
-- Compare the results with 'samePred' or 'sameType'.
canonicalApplications :: TcType -> TcType
canonicalApplications ty =
  case ty of
    TcAppTy function argument
      | (TcKindedTyCon tyCon kindArguments, arguments@(_ : _)) <- collectTypeApplications ty,
        not (tyConKeepsKindArguments tyCon) ->
          TcTyConApp tyCon (map canonicalApplications kindArguments) (map canonicalApplications arguments)
      | otherwise -> spine function argument
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon (map canonicalApplications kindArguments) (map canonicalApplications arguments)
    TcFunTy argument result -> TcFunTy (canonicalApplications argument) (canonicalApplications result)
    _ -> ty
  where
    -- The head of this application gives nothing, thus the walk does not
    -- find it again for each function part.
    spine function argument = TcAppTy (spinePart function) (canonicalApplications argument)
    spinePart function =
      case function of
        TcAppTy inner argument -> spine inner argument
        _ -> canonicalApplications function
