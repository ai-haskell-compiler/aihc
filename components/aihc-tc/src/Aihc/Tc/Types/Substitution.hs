{-# LANGUAGE BangPatterns #-}

-- | The substitution of types for type variables.
module Aihc.Tc.Types.Substitution
  ( mkAppTy,
    eraseKindArguments,
    applySubst,
    applySubstPred,
  )
where

import Aihc.Tc.Types.Application (collectTypeApplications)
import Aihc.Tc.Types.Core (Pred (..), TcType (..), TyCon (..), TyVarId (..), Unique (..), mapSame, sameObject, setTyVarKind, tvKind, tyConKeepsKindArguments)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | Apply a type to an argument.
--
-- A partial application retains its invisible kind arguments.
-- A saturated application uses its visible arguments to determine these kinds.
-- A saturated arrow becomes the function type.
--
-- A constructor whose visible arguments do not give all its kinds (see
-- 'tyConKeepsKindArguments') keeps its kind arguments in each application,
-- as @Any \@(k -> Type) a@, the default of an ambiguous @g a@.
mkAppTy :: TcType -> TcType -> TcType
mkAppTy function argument
  -- The arguments determine the kinds once they saturate the constructor.
  | (TcKindedTyCon tyCon _, arguments) <- collectTypeApplications function,
    not (tyConKeepsKindArguments tyCon) =
      if length arguments + 1 >= tyConArity tyCon
        then TcTyCon tyCon (arguments <> [argument])
        else -- A partial application must retain its invisible kind arguments.
          TcAppTy function argument
  | otherwise =
      case function of
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments (arguments <> [argument])
        TcAppTy TcArrowTy domain -> TcFunTy domain argument
        -- A type abstraction takes its kind argument. See 'typeAbstraction'.
        TcForAllTy binder body -> applySubst (Map.singleton (tvUnique binder) argument) body
        _ -> TcAppTy function argument

-- | Remove the kind arguments of each type constructor in a type. Two
-- instance heads that differ only in their kind arguments are the same
-- instance at run time. A boot file and its module can give a poly-kinded
-- constructor different kind arguments in the same written head, as
-- @IdentityT m@ in an instance of a class whose boot declaration has no
-- methods.
eraseKindArguments :: TcType -> TcType
eraseKindArguments ty =
  case ty of
    TcTyConApp tyCon _ arguments -> TcTyConApp tyCon [] (map eraseKindArguments arguments)
    TcFunTy argument result -> TcFunTy (eraseKindArguments argument) (eraseKindArguments result)
    TcAppTy function argument -> TcAppTy (eraseKindArguments function) (eraseKindArguments argument)
    TcForAllTy tyVar body -> TcForAllTy tyVar (eraseKindArguments body)
    TcQualTy predicates body -> TcQualTy predicates (eraseKindArguments body)
    _ -> ty

-- | Apply a type-variable substitution to a type.
applySubst :: Map Unique TcType -> TcType -> TcType
applySubst substitution ty0
  | Map.null substitution = ty0
  | otherwise = go ty0
  where
    -- A part that the substitution does not change stays the same object.
    -- Thus the result shares each such part with the input, and a later
    -- comparison of the two parts compares two pointers. The checker
    -- substitutes into types that hold large settled parts, as the
    -- representation of a large sum. Each part is evaluated before the
    -- comparison: a suspended part is never the same object as the input.
    go ty =
      case ty of
        TcTyVar tyVar ->
          case Map.lookup (tvUnique tyVar) substitution of
            Just replacement -> replacement
            Nothing ->
              let kind = tvKind tyVar
                  !kind' = go kind
               in if sameObject kind kind' then ty else TcTyVar (setTyVarKind kind' tyVar)
        TcMetaTv {} -> ty
        TcArrowTy -> ty
        TcTyLit {} -> ty
        TcTyConApp tyCon kindArguments arguments ->
          let !kindArguments' = mapSame go kindArguments
              !arguments' = mapSame go arguments
           in if sameObject kindArguments kindArguments' && sameObject arguments arguments'
                then ty
                else TcTyConApp tyCon kindArguments' arguments'
        TcFunTy argument result ->
          let !argument' = go argument
              !result' = go result
           in if sameObject argument argument' && sameObject result result' then ty else TcFunTy argument' result'
        TcForAllTy tyVar body ->
          let kind = tvKind tyVar
              !kind' = go kind
              !body' = applySubst (Map.delete (tvUnique tyVar) substitution) body
           in if sameObject kind kind' && sameObject body body'
                then ty
                else TcForAllTy (if sameObject kind kind' then tyVar else setTyVarKind kind' tyVar) body'
        TcQualTy predicates body -> TcQualTy (map (applySubstPred substitution) predicates) (go body)
        TcAppTy function argument ->
          let !function' = go function
              !argument' = go argument
           in if sameObject function function' && sameObject argument argument' && not (normalises function)
                then ty
                else mkAppTy function' argument'
    -- The shapes that 'mkAppTy' rewrites rather than rebuilds.
    normalises function =
      case function of
        TcTyCon {} -> True
        TcAppTy TcArrowTy _ -> True
        _ -> False

-- | Apply a type-variable substitution to a predicate.
applySubstPred :: Map Unique TcType -> Pred -> Pred
applySubstPred substitution predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> ClassPredApp className (map (applySubst substitution) classKindArguments) (map (applySubst substitution) arguments)
    EqPred left right -> EqPred (applySubst substitution left) (applySubst substitution right)
    IParamPred name payload -> IParamPred name (applySubst substitution payload)
    IrredPred constraint -> IrredPred (applySubst substitution constraint)
    QuantifiedPred variables antecedents consequent ->
      let scopedSubstitution = foldr (Map.delete . tvUnique) substitution variables
       in QuantifiedPred
            [setTyVarKind (applySubst scopedSubstitution (tvKind variable)) variable | variable <- variables]
            (map (applySubstPred scopedSubstitution) antecedents)
            (applySubstPred scopedSubstitution consequent)
