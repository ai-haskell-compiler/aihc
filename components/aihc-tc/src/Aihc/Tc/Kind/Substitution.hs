-- | The substitution in types and predicates that renames a bound variable
-- before it captures a free one.
module Aihc.Tc.Kind.Substitution
  ( substituteAvoidingCapture,
    substitutePredAvoidingCapture,
    rangeUniques,
    captureAvoidingType,
    typeVariableUniques,
  )
where

import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (reclassifyIrreduciblePred)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | Apply a substitution without capture. A binder of the type that has
-- the unique of a variable in a substituted type gets a fresh unique.
-- Other binders keep their uniques. The walk does not go into the types
-- that it substitutes.
--
-- A unique names one variable only in the run that made it. A synonym
-- from another module can thus quantify a variable with the unique of a
-- local variable in an argument, and a plain substitution would capture
-- the argument variable.
substituteAvoidingCapture :: Map Unique TcType -> TcType -> TcM TcType
substituteAvoidingCapture substitution = captureAvoidingType (rangeUniques substitution) substitution

-- | 'substituteAvoidingCapture' for a predicate.
substitutePredAvoidingCapture :: Map Unique TcType -> Pred -> TcM Pred
substitutePredAvoidingCapture substitution = captureAvoidingPred (rangeUniques substitution) substitution

rangeUniques :: Map Unique TcType -> Set.Set Unique
rangeUniques substitution = Set.fromList (concatMap typeVariableUniques (Map.elems substitution))

captureAvoidingType :: Set.Set Unique -> Map Unique TcType -> TcType -> TcM TcType
captureAvoidingType avoid substitution ty =
  case ty of
    TcTyVar tyVar ->
      pure (Map.findWithDefault (TcTyVar (setTyVarKind (applySubst substitution (tvKind tyVar)) tyVar)) (tvUnique tyVar) substitution)
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM go kindArguments
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM go kindArguments <*> mapM go arguments
    TcFunTy argument result -> TcFunTy <$> go argument <*> go result
    TcAppTy function argument -> mkAppTy <$> go function <*> go argument
    TcForAllTy tyVar body -> do
      (binder, inner) <- bindAvoidingCapture avoid substitution tyVar
      TcForAllTy binder <$> captureAvoidingType avoid inner body
    TcQualTy predicates body -> TcQualTy <$> mapM (captureAvoidingPred avoid substitution) predicates <*> go body
  where
    go = captureAvoidingType avoid substitution

captureAvoidingPred :: Set.Set Unique -> Map Unique TcType -> Pred -> TcM Pred
captureAvoidingPred avoid substitution predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> mapM go classKindArguments <*> mapM go arguments
    EqPred left right -> EqPred <$> go left <*> go right
    IParamPred name payload -> IParamPred name <$> go payload
    -- The substitution can give the constraint a class as its head. The
    -- synonym @type Optic c s t a b = forall arr. (c arr) => Optic_ arr s t
    -- a b@ of @linear-base@ is an example: @Optic Profunctor s t a b@ has
    -- the constraint @Profunctor arr@. The constraint is then a class
    -- predicate, as the same constraint in a written type.
    IrredPred constraint -> reclassifyIrreduciblePred . IrredPred =<< go constraint
    QuantifiedPred variables antecedents consequent -> do
      (binders, inner) <-
        foldM
          ( \(done, scope) variable -> do
              (binder, scope') <- bindAvoidingCapture avoid scope variable
              pure (done <> [binder], scope')
          )
          ([], substitution)
          variables
      QuantifiedPred binders <$> mapM (captureAvoidingPred avoid inner) antecedents <*> captureAvoidingPred avoid inner consequent
  where
    go = captureAvoidingType avoid substitution

-- | A binder under a substitution. It gets a fresh unique when a
-- substituted type mentions its unique, and it shadows a substituted
-- variable of the same unique.
bindAvoidingCapture :: Set.Set Unique -> Map Unique TcType -> TyVarId -> TcM (TyVarId, Map Unique TcType)
bindAvoidingCapture avoid substitution tyVar = do
  let kind = applySubst substitution (tvKind tyVar)
  binder <-
    if tvUnique tyVar `Set.member` avoid
      then copyTyVarVisibility tyVar <$> freshSkolemTvOfKind (tvName tyVar) kind
      else pure (setTyVarKind kind tyVar)
  pure (binder, Map.insert (tvUnique tyVar) (TcTyVar binder) substitution)

-- | The uniques of the type variables in a type and in their kinds.
typeVariableUniques :: TcType -> [Unique]
typeVariableUniques ty =
  case ty of
    TcTyVar tyVar -> tvUnique tyVar : typeVariableUniques (tvKind tyVar)
    TcMetaTv {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcKindedTyCon _ kindArguments -> concatMap typeVariableUniques kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap typeVariableUniques kindArguments <> concatMap typeVariableUniques arguments
    TcFunTy argument result -> typeVariableUniques argument <> typeVariableUniques result
    TcAppTy function argument -> typeVariableUniques function <> typeVariableUniques argument
    TcForAllTy tyVar body -> tvUnique tyVar : typeVariableUniques (tvKind tyVar) <> typeVariableUniques body
    TcQualTy predicates body -> concatMap predicateUniques predicates <> typeVariableUniques body
  where
    predicateUniques predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> concatMap typeVariableUniques (classKindArguments <> arguments)
        EqPred left right -> typeVariableUniques left <> typeVariableUniques right
        IParamPred _ payload -> typeVariableUniques payload
        IrredPred constraint -> typeVariableUniques constraint
        QuantifiedPred variables antecedents consequent ->
          map tvUnique variables <> concatMap predicateUniques (consequent : antecedents)
