-- | The shapes of the types that the solver for @Coercible@ relates.
module Aihc.Tc.Solve.Coercible.Shape
  ( samePair,
    splitApplication,
    constructorApplication,
    promotedApplication,
    isPromoted,
    arrowApplication,
    isRigid,
    hasRigidHead,
    isMeta,
    isMetaHeaded,
    hasForAll,
    largerThan,
  )
where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Types

-- | Whether two pairs have equal types.
samePair :: (TcType, TcType) -> (TcType, TcType) -> Bool
samePair (left, right) (left', right') = equalType left left' && equalType right right'

-- | The function and the last argument of an application.
splitApplication :: TcType -> Maybe (TcType, TcType)
splitApplication ty =
  case ty of
    TcAppTy function argument -> Just (function, argument)
    TcTyConApp constructor kindArguments arguments@(_ : _) -> Just (TcTyConApp constructor kindArguments (init arguments), last arguments)
    _ -> Nothing

-- | A partial application of a poly-kinded constructor is an application
-- spine that keeps its kind arguments.
constructorApplication :: TcType -> Maybe (TyCon, [TcType])
constructorApplication ty =
  case ty of
    TcTyCon constructor arguments -> Just (constructor, arguments)
    _
      | (TcKindedTyCon constructor _, arguments) <- collectTypeApplications ty -> Just (constructor, arguments)
      | otherwise -> Nothing

-- | The promoted data constructor of an application, its kind
-- arguments, and its arguments.
promotedApplication :: TcType -> Maybe (TyCon, [TcType], [TcType])
promotedApplication ty =
  case collectTypeApplications ty of
    (TcTyConApp constructor kindArguments headArguments, arguments)
      | isPromoted constructor -> Just (constructor, kindArguments, headArguments <> arguments)
    _ -> Nothing

-- | Whether a constructor is a promoted data constructor.
isPromoted :: TyCon -> Bool
isPromoted constructor = tyConNamespace constructor == ResolutionNamespaceTerm

-- | The arguments of an application of the arrow: none for the bare
-- arrow, one for a partial arrow, and two for a function type.
arrowApplication :: TcType -> Maybe [TcType]
arrowApplication ty =
  case ty of
    TcArrowTy -> Just []
    TcAppTy TcArrowTy argument -> Just [argument]
    TcAppTy (TcAppTy TcArrowTy argument) result -> Just [argument, result]
    TcFunTy argument result -> Just [argument, result]
    _ -> Nothing

-- | Whether a type is a rigid type variable.
isRigid :: TcType -> Bool
isRigid TcTyVar {} = True
isRigid _ = False

-- | Whether a type is a rigid type variable with arguments or without.
hasRigidHead :: TcType -> Bool
hasRigidHead ty = case ty of
  TcAppTy function _ -> hasRigidHead function
  TcTyVar {} -> True
  _ -> False

-- | Whether a type is a meta variable.
isMeta :: TcType -> Bool
isMeta TcMetaTv {} = True
isMeta _ = False

-- | Whether a type is a meta variable with arguments or without.
isMetaHeaded :: TcType -> Bool
isMetaHeaded ty = case ty of
  TcAppTy function _ -> isMetaHeaded function
  _ -> isMeta ty

-- | Whether a type contains a polytype.
hasForAll :: TcType -> Bool
hasForAll ty =
  case ty of
    TcForAllTy {} -> True
    _ -> anyTypePart (const False) hasForAll ty

-- | Whether a type has more parts than this number. The function does not
-- count the parts after that.
largerThan :: Int -> TcType -> Bool
largerThan limit start = remaining limit start < 0
  where
    remaining count ty
      | count < 0 = count
      | otherwise = foldl' remaining (count - 1) (parts ty)
    parts ty =
      case ty of
        TcTyConApp _ kindArguments arguments -> kindArguments <> arguments
        TcFunTy argument result -> [argument, result]
        TcAppTy function argument -> [function, argument]
        TcForAllTy binder body -> [tvKind binder, body]
        TcQualTy _ body -> [body]
        TcTyVar {} -> []
        TcMetaTv {} -> []
        TcArrowTy -> []
        TcTyLit {} -> []
