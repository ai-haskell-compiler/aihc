-- | Tidy diagnostics for display.
--
-- Meta-variable uniques are internal and not stable.
-- Before a diagnostic leaves the type checker, this module renames each
-- unsolved meta-variable to a display name such as @t0@.
-- The names follow the order of first appearance in the diagnostic.
-- The pass skips names that rigid type variables in the same diagnostic use.
-- This mirrors the GHC @tidyType@ pass for error messages.
module Aihc.Tc.Tidy
  ( tidyDiagnostic,
    tidyErrorKind,
    tidyType,
    typeMetas,
    predMetas,
  )
where

import Aihc.Tc.Constraint (EqProvenance (..), TypeTrace (..))
import Aihc.Tc.Error
import Aihc.Tc.Types
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

type TidyEnv = Map Unique TyVarId

-- | Rename the meta-variables of one diagnostic to display names.
tidyDiagnostic :: TcKinds -> TcDiagnostic -> TcDiagnostic
tidyDiagnostic kinds diagnostic =
  diagnostic {diagKind = tidyErrorKind kinds (diagKind diagnostic)}

-- | Rename the meta-variables of one error kind to display names.
tidyErrorKind :: TcKinds -> TcErrorKind -> TcErrorKind
tidyErrorKind kinds kind =
  case kind of
    UnificationError left right origin provenance ->
      let env = mkTidyEnv kinds (provenanceTypes provenance ++ [left, right]) []
       in UnificationError (tidyTypeWith env left) (tidyTypeWith env right) origin (tidyProvenance env <$> provenance)
    OccursCheckError variable ty ->
      let env = mkTidyEnv kinds [variable, ty] []
       in OccursCheckError (tidyTypeWith env variable) (tidyTypeWith env ty)
    KindMismatch expected actual ->
      let env = mkTidyEnv kinds [expected, actual] []
       in KindMismatch (tidyTypeWith env expected) (tidyTypeWith env actual)
    UnsolvedWanted predicate origin ->
      let env = mkTidyEnv kinds [] [predicate]
       in UnsolvedWanted (tidyPredWith env predicate) origin
    InjectivityLimit limit predicate ->
      let env = mkTidyEnv kinds [] [predicate]
       in InjectivityLimit limit (tidyPredWith env predicate)
    TopLevelUnliftedBinding name ty ->
      TopLevelUnliftedBinding name (tidyType kinds ty)
    MissingTopLevelSignature name ty ->
      MissingTopLevelSignature name (tidyType kinds ty)
    RepresentationPolymorphicFunctionArgument name ty ->
      RepresentationPolymorphicFunctionArgument name (tidyType kinds ty)
    InstanceFunDepCoverage predicate determiners determined ->
      let env = mkTidyEnv kinds [] [predicate]
       in InstanceFunDepCoverage (tidyPredWith env predicate) determiners determined
    InstanceFunDepConflict predicate other determiners determined ->
      let env = mkTidyEnv kinds [] [predicate, other]
       in InstanceFunDepConflict (tidyPredWith env predicate) (tidyPredWith env other) determiners determined
    FunDepUnknownTyVar {} -> kind
    UnboundVariable {} -> kind
    OtherError {} -> kind

-- | Rename the meta-variables of one type.
tidyType :: TcKinds -> TcType -> TcType
tidyType kinds ty = tidyTypeWith (mkTidyEnv kinds [ty] []) ty

provenanceTypes :: Maybe EqProvenance -> [TcType]
provenanceTypes provenance =
  case provenance of
    Nothing -> []
    Just eq -> [typeTraceType (eqActualTrace eq), typeTraceType (eqExpectedTrace eq)]

tidyProvenance :: TidyEnv -> EqProvenance -> EqProvenance
tidyProvenance env provenance =
  provenance
    { eqActualTrace = tidyTrace (eqActualTrace provenance),
      eqExpectedTrace = tidyTrace (eqExpectedTrace provenance)
    }
  where
    tidyTrace trace = trace {typeTraceType = tidyTypeWith env (typeTraceType trace)}

mkTidyEnv :: TcKinds -> [TcType] -> [Pred] -> TidyEnv
mkTidyEnv kinds types predicates =
  Map.fromList (zip metas (zipWith displayVariable freshNames metas))
  where
    metas = orderedNub (concatMap typeMetas types ++ concatMap predMetas predicates)
    usedNames = Set.fromList (concatMap typeNames types ++ concatMap predNames predicates)
    freshNames = filter (`Set.notMember` usedNames) [T.pack ('t' : show n) | n <- [0 :: Int ..]]
    -- A display variable stands for an unsolved meta, whose kind the
    -- diagnostic does not show. It still needs one, so give it the kind of
    -- an ordinary type.
    displayVariable name unique = mkTyVarId name unique (typeKind kinds)

orderedNub :: [Unique] -> [Unique]
orderedNub = go Set.empty
  where
    go _ [] = []
    go seen (unique : rest)
      | Set.member unique seen = go seen rest
      | otherwise = unique : go (Set.insert unique seen) rest

typeMetas :: TcType -> [Unique]
typeMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    TcArrowTy -> []
    TcTyLit {} -> []
    TcTyVar {} -> []
    TcKindedTyCon _ kindArgs -> concatMap typeMetas kindArgs
    TcTyConApp _ kindArgs args -> concatMap typeMetas kindArgs <> concatMap typeMetas args
    TcFunTy argument result -> typeMetas argument ++ typeMetas result
    TcForAllTy _ body -> typeMetas body
    TcQualTy preds body -> concatMap predMetas preds ++ typeMetas body
    TcAppTy function argument -> typeMetas function ++ typeMetas argument

predMetas :: Pred -> [Unique]
predMetas predicate =
  case predicate of
    ClassPredApp _ classKindArguments args -> concatMap typeMetas (classKindArguments <> args)
    EqPred left right -> typeMetas left ++ typeMetas right
    IParamPred _ payload -> typeMetas payload
    IrredPred constraint -> typeMetas constraint
    QuantifiedPred _ antecedents consequent -> concatMap predMetas antecedents ++ predMetas consequent

typeNames :: TcType -> [Text]
typeNames ty =
  case ty of
    TcMetaTv {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcTyVar tv -> [tvName tv]
    TcKindedTyCon _ kindArgs -> concatMap typeNames kindArgs
    TcTyConApp _ kindArgs args -> concatMap typeNames kindArgs <> concatMap typeNames args
    TcFunTy argument result -> typeNames argument ++ typeNames result
    TcForAllTy tv body -> tvName tv : typeNames body
    TcQualTy preds body -> concatMap predNames preds ++ typeNames body
    TcAppTy function argument -> typeNames function ++ typeNames argument

predNames :: Pred -> [Text]
predNames predicate =
  case predicate of
    ClassPredApp _ classKindArguments args -> concatMap typeNames (classKindArguments <> args)
    EqPred left right -> typeNames left ++ typeNames right
    IParamPred _ payload -> typeNames payload
    IrredPred constraint -> typeNames constraint
    QuantifiedPred variables antecedents consequent ->
      map tvName variables ++ concatMap predNames antecedents ++ predNames consequent

tidyTypeWith :: TidyEnv -> TcType -> TcType
tidyTypeWith env ty =
  case ty of
    TcMetaTv unique -> maybe ty TcTyVar (Map.lookup unique env)
    TcArrowTy -> ty
    TcTyLit {} -> ty
    TcTyVar {} -> ty
    TcKindedTyCon tyCon kindArgs -> TcKindedTyCon tyCon (map (tidyTypeWith env) kindArgs)
    TcTyConApp tyCon kindArgs args -> TcTyConApp tyCon (map (tidyTypeWith env) kindArgs) (map (tidyTypeWith env) args)
    TcFunTy argument result -> TcFunTy (tidyTypeWith env argument) (tidyTypeWith env result)
    TcForAllTy tv body -> TcForAllTy tv (tidyTypeWith env body)
    TcQualTy preds body -> TcQualTy (map (tidyPredWith env) preds) (tidyTypeWith env body)
    -- Renaming a meta cannot saturate an arrow that the type did not
    -- already have saturated, so this rebuilds rather than renormalises.
    TcAppTy function argument -> TcAppTy (tidyTypeWith env function) (tidyTypeWith env argument)

tidyPredWith :: TidyEnv -> Pred -> Pred
tidyPredWith env predicate =
  case predicate of
    ClassPredApp tyCon classKindArguments args -> ClassPredApp tyCon (map (tidyTypeWith env) classKindArguments) (map (tidyTypeWith env) args)
    EqPred left right -> EqPred (tidyTypeWith env left) (tidyTypeWith env right)
    IParamPred name payload -> IParamPred name (tidyTypeWith env payload)
    IrredPred constraint -> IrredPred (tidyTypeWith env constraint)
    QuantifiedPred variables antecedents consequent ->
      QuantifiedPred variables (map (tidyPredWith env) antecedents) (tidyPredWith env consequent)
