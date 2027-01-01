{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
-- The finalize walk visits each node of a module. Without a specialised
-- 'walk', each step calls the 'Applicative' methods of 'TcM' through a
-- dictionary.
{-# OPTIONS_GHC -fspecialise-aggressively #-}

-- | Finalize the type checker information after constraint solving.
module Aihc.Tc.Finalize
  ( finalizeModuleTc,
    recordSchemeKindArguments,
  )
where

import Aihc.Tc.Annotations
  ( TcAnnotation (..),
    TcCastAnnotation (..),
    TcClassAnnotation (..),
    TcClassMethodAnnotation (..),
    TcCoercedInstance (..),
    TcCoercedMethod (..),
    TcMethodCast (..),
    TcDerivingContext (..),
    TcDerivingPlan (..),
    TcDerivingStrategy (..),
    TcDictBinderAnnotation (..),
    TcInstanceAnnotation (..),
    TcInstanceMethodAnnotation (..),
    TcMatchArityCast (..),
    renderTcType,
    typeAnnotation,
  )
import Aihc.Tc.Env (AssociatedTypeInfo (..), DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), TyConInfo (..), TypeFamilyInstanceInfo (..))
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..), EvVar)
import Aihc.Tc.Kind (defaultKindMetas, typeVariableUniques)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (reclassifyIrreduciblePred, reduceTypeFamilies)
import Aihc.Tc.Syntax (Module)
import Aihc.Tc.Syntax.Traverse (FactWalk (..), Walk (..), Walkable (..), idWalk)
import Aihc.Tc.Tidy (tidyType)
import Aihc.Tc.Types
  ( GlobalName,
    Pred (..),
    TcKinds,
    TcType (..),
    TcTypeApplicationKinds (..),
    TyCon,
    TyVarId,
    TypeScheme (..),
    Unique (..),
    anyTypePart,
    constraintKind,
    isEqualityTyCon,
    keepPredDepths,
    tvKind,
    tvUnique,
    typeApplicationKindsWith,
    typeKind,
    typeKindWith,
    typeMentionsMeta,
    pattern KFun,
  )
import Aihc.Tc.Zonk (SettledWalk (..), defaultPredKinds, defaultTyVarKinds, defaultTypeKinds, openResultKindScheme, walkSettled, zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.DeepSeq (rnf)
import Control.Monad (mfilter, zipWithM, (>=>))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set

-- | Put the solutions of the solver into the tree that the type checker
-- works on. Each type is zonked, and each evidence variable of a wanted
-- constraint gets its solved evidence. The walk covers every syntax
-- constructor, so no unsolved item can escape.
finalizeModuleTc :: Module -> TcM Module
finalizeModuleTc = finalizeSyntax

-- | Finalize a part of the tree with the function for each kind of
-- information.
finalizeSyntax :: (Walkable a) => a -> TcM a
finalizeSyntax =
  walk
    idWalk
      { walkPlainNames = False,
        walkWrittenTypes = False,
        walkTcAnnotation = finalizeAnnotation,
        walkCheckedType = fmap tcAnnType . finalizeAnnotation . typeAnnotation,
        walkFacts =
          FactWalk
            { factCast = finalizeCastAnnotation,
              factMatchArityCast = finalizeMatchArityCast,
              -- The checker writes the facts of a family instance, a class,
              -- and a deriving plan as final information. They keep their
              -- value, but they must not have a meta variable.
              factTypeFamilyInstance = \info ->
                info <$ rejectMeta "finalized type-family instance annotation" (firstMetaTypeFamilyInstance info),
              factDataFamilyInstance = \info ->
                info <$ rejectMeta "finalized data-family instance annotation" (firstMetaDataFamilyInstance info),
              factClass = \annotation ->
                annotation <$ rejectMeta "finalized class annotation" (firstMetaClassAnnotation annotation),
              factDerivingPlan = \plan ->
                plan <$ rejectMeta "finalized deriving annotation" (firstMetaDerivingPlan plan),
              factInstance = finalizeInstanceAnnotation,
              factInstanceMethod = \(TcInstanceMethodAnnotation name ty) -> do
                finalized <- finalizeType ty
                rejectMeta "instance method annotation" (firstMetaType finalized)
                pure (TcInstanceMethodAnnotation name finalized),
              -- The matcher, builder, and selector equations are syntax in
              -- the information. The walk finalizes them as it does the
              -- tree.
              factPatSynEquations = id
            }
      }

-- | Finalize a cast. A cast whose proof is not needed goes away. A cast
-- that the generator wrote has the evidence variable of its wanted
-- equality as its proof, or the @sym@ of that variable.
finalizeCastAnnotation :: TcCastAnnotation -> TcM (Maybe TcCastAnnotation)
finalizeCastAnnotation cast@(TcCastAnnotation written ty) =
  case written of
    Just (CoVar ev) -> solved id ev
    Just (Sym (CoVar ev)) -> solved symmetric ev
    _ -> pure (Just cast)
  where
    solved orient ev = do
      evidence <- evidenceForEvVar ty ev >>= zonkProofEvidence
      case evidence of
        EvCoercion (Refl _) -> do
          target <- finalizeProofType ty
          pure $ case firstMetaType target of
            Nothing -> Just (TcCastAnnotation Nothing target)
            Just {} -> Nothing
        EvCoercion proof -> do
          let oriented = orient proof
          target <- finalizeProofType ty
          rejectMeta "cast annotation" (firstMetaCoercion oriented <|> firstMetaType target)
          pure (Just (TcCastAnnotation (Just oriented) target))
        EvVarTerm _ -> pure Nothing
        _ -> abortTc "a result cast requires equality evidence"

-- | Finalize the arity cast of an equation. A cast that the generator
-- wrote has the evidence variable of its wanted equality as its proof.
finalizeMatchArityCast :: TcMatchArityCast -> TcM (Maybe TcMatchArityCast)
finalizeMatchArityCast cast@(TcMatchArityCast written ty) =
  case written of
    Just (CoVar ev) -> do
      evidence <- evidenceForEvVar ty ev >>= zonkProofEvidence
      arrow <- zonkType ty
      case evidence of
        EvCoercion (Refl _) -> do
          rejectMeta "match arity cast annotation" (firstMetaType arrow)
          pure (Just (TcMatchArityCast Nothing arrow))
        EvCoercion proof -> do
          rejectMeta "match arity cast annotation" (firstMetaCoercion proof <|> firstMetaType arrow)
          pure (Just (TcMatchArityCast (Just proof) arrow))
        EvVarTerm _ -> pure Nothing
        _ -> abortTc "a match arity cast requires equality evidence"
    _ -> pure (Just cast)

-- | Finalize the type and kind copies that an instance header retains.
finalizeInstanceAnnotation :: TcInstanceAnnotation -> TcM TcInstanceAnnotation
finalizeInstanceAnnotation annotation = do
  dictionaryType <- finalizeType (tcInstanceDictType annotation)
  variables <- mapM defaultTyVarKinds (tcInstanceTyVars annotation)
  headTypes <- mapM finalizeType (tcInstanceHeadTypes annotation)
  classVariables <- mapM defaultTyVarKinds (tcInstanceClassTyVars annotation)
  methods <- mapM finalizeMethod (tcInstanceClassMethods annotation)
  -- An instance variable that the head does not bind, as @v'@ in
  -- @instance (v ~~ v', Zero v') => Zero (Codensity v)@, is a meta
  -- variable in the evidence of a dictionary of that instance. The solver
  -- binds it after the evidence is built.
  superClasses <- mapM (traverse zonkEvTerm) (tcInstanceSuperClasses annotation)
  defaultMethodEvidence <- mapM (traverse (mapM zonkEvTerm)) (tcInstanceDefaultMethodEvidence annotation)
  defaultMethodTypes <- mapM (traverse (mapM finalizeType)) (tcInstanceDefaultMethodTypes annotation)
  -- The evidence of a derived instance that reuses another instance can
  -- have the same kind of variable: deriving via @W O@ uses
  -- @instance (Dim v ~ 'S k) => F1 (W v)@, and the solver binds @k@ only
  -- after the evidence is built.
  coerced <- traverse (\body -> (\evidence -> body {tcCoercedEvidence = evidence}) <$> traverse zonkEvTerm (tcCoercedEvidence body)) (tcInstanceCoerced annotation)
  let finalized =
        annotation
          { tcInstanceDictType = dictionaryType,
            tcInstanceTyVars = variables,
            tcInstanceHeadTypes = headTypes,
            tcInstanceClassTyVars = classVariables,
            tcInstanceClassMethods = methods,
            tcInstanceSuperClasses = superClasses,
            tcInstanceDefaultMethodEvidence = defaultMethodEvidence,
            tcInstanceDefaultMethodTypes = defaultMethodTypes,
            tcInstanceCoerced = coerced
          }
  rejectMeta "finalized instance annotation" (firstMetaInstanceAnnotation finalized)
  pure finalized
  where
    finalizeMethod method = do
      ty <- finalizeType (tcClassMethodType method)
      variables <- mapM defaultTyVarKinds (tcClassMethodTyVars method)
      dictionaryType <- finalizeType (tcClassMethodDictType method)
      pure
        method
          { tcClassMethodType = ty,
            tcClassMethodTyVars = variables,
            tcClassMethodDictType = dictionaryType
          }

-- | Finalize an annotation. An evidence term that the generator wrote is
-- the evidence variable of a wanted constraint, and it gets the solved
-- evidence of that constraint.
--
-- Most annotations have only final types, before or after the zonk. The
-- test of 'typeIsFinal' then takes the place of the later walks.
finalizeAnnotation :: TcAnnotation -> TcM TcAnnotation
finalizeAnnotation pending = do
  final <- annotationHasFinalTypes pending
  if final
    then finalizeAnnotationEvidence pending >>= finish
    else do
      ty <- zonkType (tcAnnType pending)
      typeBinders <- mapM zonkTypeBinder (tcAnnTypeBinders pending)
      typeArgs <- mapM zonkType (tcAnnTypeArgs pending)
      termArgTypes <- mapM zonkType (tcAnnTermArgTypes pending)
      annotation <-
        finalizeAnnotationEvidence
          pending {tcAnnType = ty, tcAnnTypeBinders = typeBinders, tcAnnTypeArgs = typeArgs, tcAnnTermArgTypes = termArgTypes}
      finalNow <- annotationHasFinalTypes annotation
      if finalNow then finish annotation else complete annotation
  where
    -- The types are final, thus only the evidence can have a meta variable.
    finish annotation =
      case firstOf firstMetaEvTerm (tcAnnEvidenceTerms annotation) <|> firstOf firstMetaEvTerm (tcAnnEvidenceBinders annotation) of
        Nothing -> pure annotation
        Just {} -> complete annotation
    -- The defaults leave no meta variable in the annotation: the walk
    -- stops only when it finds none.
    complete = defaultUnsolvedAnnotationMetas >=> recordAnnotationKindArguments

-- | Finalize the evidence of an annotation.
finalizeAnnotationEvidence :: TcAnnotation -> TcM TcAnnotation
finalizeAnnotationEvidence annotation =
  case (tcAnnEvidenceTerms annotation, tcAnnEvidenceBinders annotation) of
    ([], []) -> pure annotation
    (terms, binders) -> do
      terms' <- mapM (finalizeEvidence (tcAnnType annotation)) terms
      binders' <- mapM (finalizeEvidence (tcAnnType annotation)) binders
      pure annotation {tcAnnEvidenceTerms = terms', tcAnnEvidenceBinders = binders'}

-- | Whether the finalization of the types of an annotation gives them back
-- as they are. See 'typeIsFinal'.
annotationHasFinalTypes :: TcAnnotation -> TcM Bool
annotationHasFinalTypes annotation = do
  kinds <- getKinds
  getsTcState $ \state ->
    typeIsFinal kinds state (tcAnnType annotation)
      && all (typeIsFinal kinds state) (tcAnnTypeArgs annotation)
      && all (typeIsFinal kinds state) (tcAnnTermArgTypes annotation)
      && all (typeIsFinal kinds state . TcTyVar) (tcAnnTypeBinders annotation)

-- | Whether a type is small, has no meta variable, and stays the same in
-- 'zonkType', 'defaultTypeKinds', and 'recordKindArguments' with no
-- expected kind. One walk thus takes the place of a walk for each of them.
-- A large type gives 'False', because these functions have tables for
-- large types.
typeIsFinal :: TcKinds -> TcState -> TcType -> Bool
typeIsFinal kinds state ty =
  case ty of
    -- Many types are a meta variable before the zonk.
    TcMetaTv {} -> False
    _ -> walkSettled NeedsFinalization kinds state largeTypeSize ty > 0

-- | Record the kind arguments that no visible argument gives in the types
-- of an annotation. See 'recordKindArguments'.
recordAnnotationKindArguments :: TcAnnotation -> TcM TcAnnotation
recordAnnotationKindArguments annotation = do
  ty <- recordKindArguments Nothing (tcAnnType annotation)
  typeArgs <- mapM (recordKindArguments Nothing) (tcAnnTypeArgs annotation)
  termArgTypes <- mapM (recordKindArguments Nothing) (tcAnnTermArgTypes annotation)
  pure annotation {tcAnnType = ty, tcAnnTypeArgs = typeArgs, tcAnnTermArgTypes = termArgTypes}

defaultUnsolvedAnnotationMetas :: TcAnnotation -> TcM TcAnnotation
defaultUnsolvedAnnotationMetas annotation =
  case firstMetaTcAnnotation annotation of
    Nothing -> pure annotation
    Just meta -> do
      _ <- defaultKindMetas (TcMetaTv meta)
      solution <- readMetaTv meta
      case solution of
        Just {} -> pure ()
        Nothing -> do
          kinds <- getKinds
          rawKind <- defaultKindMetas =<< readMetaTvKind meta
          kind <- case rawKind of
            TcMetaTv kindMeta -> do
              writeMetaTv kindMeta (typeKind kinds)
              pure (typeKind kinds)
            _ -> pure rawKind
          writeMetaTv meta =<< undeterminedTypeOfKind kind
      annotation' <- zonkTcAnnotation annotation
      defaultUnsolvedAnnotationMetas annotation'

zonkTcAnnotation :: TcAnnotation -> TcM TcAnnotation
zonkTcAnnotation annotation =
  TcAnnotation
    <$> zonkType (tcAnnType annotation)
    <*> mapM zonkTypeBinder (tcAnnTypeBinders annotation)
    <*> mapM zonkType (tcAnnTypeArgs annotation)
    <*> mapM zonkEvTerm (tcAnnEvidenceTerms annotation)
    <*> mapM zonkEvTerm (tcAnnEvidenceBinders annotation)
    <*> mapM zonkType (tcAnnTermArgTypes annotation)
    <*> pure (tcAnnInferredTypeArgs annotation)

zonkTypeBinder :: TyVarId -> TcM TyVarId
zonkTypeBinder binder = do
  binderType <- zonkType (TcTyVar binder)
  case binderType of
    TcTyVar binder' -> pure binder'
    _ -> abortTc "internal type annotation error: type binder zonked to a non-variable"

-- | Reverse a proof, cancelling a symmetry rather than stacking one.
symmetric :: Coercion -> Coercion
symmetric proof =
  case proof of
    Sym inner -> inner
    _ -> Sym proof

-- | Finalize one evidence term of an annotation.
finalizeEvidence :: TcType -> EvTerm -> TcM EvTerm
finalizeEvidence contextType term =
  case term of
    EvVarTerm ev -> evidenceForEvVar contextType ev >>= zonkEvTerm
    _ -> zonkEvTerm term

evidenceForEvVar :: TcType -> EvVar -> TcM EvTerm
evidenceForEvVar contextType ev = do
  maybeEvidence <- lookupEvidence ev
  case maybeEvidence of
    Just evidence -> pure evidence
    Nothing -> do
      -- A reported type error can leave a wanted constraint without
      -- evidence. Keep the placeholder so the error reaches the user.
      kinds <- getKinds
      errorCount <- currentErrorCount
      if errorCount > 0
        then pure (EvVarTerm ev)
        else abortTc ("internal type annotation error: missing evidence for " <> show ev <> " while finalizing " <> renderTcType (tidyType kinds contextType))

-- | Zonk the evidence of a cast. A reflexive proof stays as it is,
-- because the cast then drops the proof.
zonkProofEvidence :: EvTerm -> TcM EvTerm
zonkProofEvidence evidence =
  case evidence of
    EvCoercion (Refl _) -> pure evidence
    _ -> zonkEvTerm evidence

zonkEvTerm :: EvTerm -> TcM EvTerm
zonkEvTerm evTerm =
  case evTerm of
    EvVarTerm ev -> do
      -- Follow a solved evidence variable to its term.
      maybeEvidence <- lookupEvidence ev
      case maybeEvidence of
        Just evidence -> zonkEvTerm evidence
        Nothing -> pure (EvVarTerm ev)
    EvGiven pred' ->
      EvGiven <$> finalizePred pred'
    EvDict origin name typeArgs evidence ->
      EvDict origin name <$> mapM finalizeType typeArgs <*> mapM zonkEvTerm evidence
    EvCoercible constructor left right ->
      EvCoercible constructor <$> finalizeType left <*> finalizeType right
    EvWithDict adapter arguments fieldType target targetArguments proof ->
      EvWithDict adapter <$> mapM finalizeType arguments <*> finalizeType fieldType <*> pure target <*> mapM finalizeType targetArguments <*> zonkCoercion proof
    EvEqualityDict constructor left right proof ->
      EvEqualityDict constructor <$> finalizeType left <*> finalizeType right <*> zonkCoercion proof
    EvCoercion coercion ->
      EvCoercion <$> zonkCoercion coercion
    EvSuperClass evidence sourceOrigin sourcePredicate fieldTypes index ->
      EvSuperClass <$> zonkEvTerm evidence <*> pure sourceOrigin <*> finalizePred sourcePredicate <*> mapM finalizeType fieldTypes <*> pure index
    EvCast evidence coercion -> do
      evidence' <- zonkEvTerm evidence
      proof <- zonkCoercion coercion
      -- A cast that needs no proof goes away, as in 'finalizeCastAnnotation'
      -- and in the rewritten givens of "Aihc.Tc.Solve.Congruence".
      pure $
        if reflexiveProof proof
          then evidence'
          else EvCast evidence' proof
    EvTypeable origin ty constructor kindArguments arguments ->
      EvTypeable origin <$> finalizeType ty <*> pure constructor <*> mapM (\(kind, evidence) -> (,) <$> finalizeType kind <*> zonkEvTerm evidence) kindArguments <*> mapM zonkEvTerm arguments
    EvTypeableLiteral origin ty helperOrigin helper evidence ->
      EvTypeableLiteral origin <$> finalizeType ty <*> pure helperOrigin <*> pure helper <*> zonkEvTerm evidence
    EvTypeableApp origin function argument functionEvidence argumentEvidence ->
      EvTypeableApp origin <$> finalizeType function <*> finalizeType argument <*> zonkEvTerm functionEvidence <*> zonkEvTerm argumentEvidence
    EvTypeLit origin ty literal ->
      EvTypeLit origin <$> finalizeType ty <*> pure literal
    EvHasField classTyCon arguments recordType fieldType label constructors ->
      EvHasField classTyCon <$> mapM finalizeType arguments <*> finalizeType recordType <*> finalizeType fieldType <*> pure label <*> pure constructors
    EvTypeLam variable body ->
      EvTypeLam <$> defaultTyVarKinds variable <*> zonkEvTerm body
    EvDictLam predicate binderType body ->
      EvDictLam <$> finalizePred predicate <*> finalizeType binderType <*> zonkEvTerm body
    EvTypeApp function argument ->
      EvTypeApp <$> zonkEvTerm function <*> finalizeType argument
    EvDictApp function argument ->
      EvDictApp <$> zonkEvTerm function <*> zonkEvTerm argument
    EvRecursive predicate dictionaryType body ->
      EvRecursive <$> finalizePred predicate <*> finalizeType dictionaryType <*> zonkEvTerm body
    EvRecursiveGroup bindings body ->
      EvRecursiveGroup
        <$> mapM (\(predicate, dictionaryType, dictionary) -> (,,) <$> finalizePred predicate <*> finalizeType dictionaryType <*> zonkEvTerm dictionary) bindings
        <*> zonkEvTerm body
    EvCallStackPush origin function site parent ->
      EvCallStackPush origin function site <$> zonkEvTerm parent
    EvCallStackEmpty origin ->
      pure (EvCallStackEmpty origin)
    EvExceptionContextEmpty origin ->
      pure (EvExceptionContextEmpty origin)

finalizeType :: TcType -> TcM TcType
finalizeType = unlessFinal (zonkType >=> defaultTypeKinds >=> recordKindArguments Nothing)

-- | Finalize a type of a cast or of a proof. An open kind of a type
-- variable stays open.
finalizeProofType :: TcType -> TcM TcType
finalizeProofType = unlessFinal (zonkType >=> recordKindArguments Nothing)

-- | Do the steps of the finalization only for a type that they can change.
unlessFinal :: (TcType -> TcM TcType) -> TcType -> TcM TcType
unlessFinal steps ty = do
  kinds <- getKinds
  final <- getsTcState (\state -> typeIsFinal kinds state ty)
  if final then pure ty else steps ty

-- | Record the kind arguments in the scheme of a term, as
-- 'recordKindArguments' does for an annotation. Another module reads the
-- scheme from the interface, and the visible arguments of an application
-- in it do not always give its kind arguments.
recordSchemeKindArguments :: TypeScheme -> TcM TypeScheme
recordSchemeKindArguments scheme@(Scheme inferred specified predicates body) = do
  recorded <- recordKindArguments Nothing (TcQualTy predicates body)
  pure $ case recorded of
    TcQualTy predicates' body' -> keepPredDepths scheme (Scheme inferred specified predicates' body')
    _ -> scheme

-- | Record the kind arguments of a saturated type constructor application
-- when its visible arguments do not give them.
--
-- The kind of a type constructor can have a variable that only its result
-- kind mentions, as @k'@ in @Fst :: forall k k'. k -> k'@. 'mkAppTy'
-- drops the kind arguments of a saturated application, because the
-- visible arguments usually give them. For @Fst (T, T)@ they do not give
-- @k'@, and the desugarer cannot find it. Then this function writes the
-- application with its kind arguments, as @Fst \@Type \@Type (T, T)@.
--
-- The reduct of the application gives the kind when the application
-- reduces: @Fst (T, T)@ is @T@, of kind 'Type'. Otherwise the place of the
-- type gives the kind: a side of an arrow, a side of an equality, or a
-- constraint. If neither gives the kind, the application stays as it is.
--
-- The type must be zonked and its kinds defaulted. A type with no such
-- application is given back as it is.
--
-- With no expected kind, the result for a large type with no meta variable
-- goes into a table. Finalization gives the same large type to many
-- annotations, and the walk of 'typeHasOpenResultKind' looks up each type
-- constructor in the type.
recordKindArguments :: Maybe TcType -> TcType -> TcM TcType
recordKindArguments expected ty
  | Nothing <- expected,
    isLargeType ty,
    not (typeMentionsMeta ty) = do
      known <- lookupKindArgumentsRecord ty
      case known of
        Just result -> pure result
        Nothing -> do
          result <- record
          recordKindArgumentsRecord ty result
          pure result
  | otherwise = record
  where
    -- A type constructor with no kind variables does not have an open
    -- result kind. Thus the check looks up only the type constructors
    -- with kind variables.
    record = do
      polymorphic <- getsTcState (flip stateKindPolymorphicTyCon)
      if typeHasOpenResultKind polymorphic ty
        then do
          globals <- getsTcState (flip stateTyCon)
          kinds <- getKinds
          recordKindArgumentsIn kinds globals polymorphic expected ty
        else pure ty

-- | The first lookup finds each type constructor. The second lookup finds
-- only the type constructors with kind variables. See
-- 'stateKindPolymorphicTyCon'.
recordKindArgumentsIn :: TcKinds -> (GlobalName -> Maybe TyConInfo) -> (TyCon -> Maybe TyConInfo) -> Maybe TcType -> TcType -> TcM TcType
recordKindArgumentsIn kinds globals polymorphic = go
  where
    kindEnv = fmap tciKindScheme . globals
    go expected ty =
      case ty of
        TcTyConApp tyCon headKinds arguments -> do
          -- The two sides of an equality have one kind, and each side can
          -- give it.
          let argumentKinds
                | isEqualityTyCon kinds tyCon,
                  [left, right] <- arguments =
                    [kindOf right, kindOf left]
                | otherwise = []
          arguments' <- zipWithM go (argumentKinds <> repeat Nothing) arguments
          let application = TcTyConApp tyCon headKinds arguments'
          case openResultKindScheme polymorphic tyCon (length arguments') of
            Just variables
              -- The type checker kept the kind arguments of this application.
              | null headKinds,
                not (determined tyCon arguments' variables) -> do
                  reduced <- reduceTypeFamilies application
                  -- The reduct can be a stuck application with an open
                  -- result kind, as @TypeError msg@. Its kind is then the
                  -- result kind variable of the scheme, and that variable
                  -- is not in scope. Thus the kind of the reduct is used
                  -- only if each variable in it is in the application or
                  -- in the reduct.
                  let visible = Set.fromList (typeVariableUniques application <> typeVariableUniques reduced)
                      inScope kind = all (`Set.member` visible) (typeVariableUniques kind)
                      reducedKind
                        | reduced /= application = mfilter inScope (kindOf reduced)
                        | otherwise = Nothing
                  -- Calculate the result now. A lazy result keeps the kind
                  -- environment in memory until a consumer reads the type.
                  case mapMaybe (kindArguments tyCon arguments' variables) [reducedKind, expected] of
                    kindArguments' : _ -> rnf kindArguments' `seq` pure (foldl TcAppTy (TcKindedTyCon tyCon kindArguments') arguments')
                    [] -> pure application
            _ -> pure application
        -- A side of an arrow has a kind @TYPE r@. The type checker
        -- defaults an open representation to the lifted one.
        TcFunTy argument result -> TcFunTy <$> go (Just (typeKind kinds)) argument <*> go (Just (typeKind kinds)) result
        TcForAllTy tyVar body -> TcForAllTy tyVar <$> go expected body
        TcQualTy predicates body -> TcQualTy <$> mapM (recordPredKindArguments go anyKindOf kinds) predicates <*> go expected body
        -- The kind of the function gives the kind of the argument, as
        -- @Type@ for @Param n a@ in @f (Param n a)@ when @f :: Type -> Type@.
        TcAppTy function argument -> do
          let argumentKind
                | typeHasOpenResultKind polymorphic argument,
                  Just (KFun kind _) <- kindOf function =
                    Just kind
                | otherwise = Nothing
          TcAppTy <$> go Nothing function <*> go argumentKind argument
        _ -> pure ty
    kindOf argument =
      case anyKindOf argument of
        Just kind | not (typeMentionsMeta kind) -> Just kind
        _ -> Nothing
    anyKindOf argument = either (const Nothing) Just (typeKindWith kinds kindEnv argument)
    determined tyCon arguments variables =
      case typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing of
        Right checked -> all (\variable -> Map.member (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables
        Left _ -> False
    kindArguments tyCon arguments variables maybeKind = do
      kind <- maybeKind
      checked <- either (const Nothing) Just (typeApplicationKindsWith kinds kindEnv tyCon arguments (Just kind))
      mapM (\variable -> Map.lookup (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables

recordPredKindArguments :: (Maybe TcType -> TcType -> TcM TcType) -> (TcType -> Maybe TcType) -> TcKinds -> Pred -> TcM Pred
recordPredKindArguments record kindOf kinds predicate =
  case predicate of
    EqPred left right ->
      EqPred <$> record (kindOf right) left <*> record (kindOf left) right
    IrredPred constraint -> IrredPred <$> record (Just (constraintKind kinds)) constraint
    _ -> pure predicate

-- | Whether a type has an application that 'recordKindArguments' can
-- change. An application that has its kind arguments does not change, but
-- its visible arguments can.
typeHasOpenResultKind :: (TyCon -> Maybe TyConInfo) -> TcType -> Bool
typeHasOpenResultKind globals = go
  where
    go ty =
      case ty of
        TcTyConApp tyCon headKinds arguments ->
          (null headKinds && isJust (openResultKindScheme globals tyCon (length arguments))) || any go arguments
        _ -> anyTypePart (predHasOpenResultKind globals) go ty

predHasOpenResultKind :: (TyCon -> Maybe TyConInfo) -> Pred -> Bool
predHasOpenResultKind globals predicate =
  case predicate of
    EqPred left right -> typeHasOpenResultKind globals left || typeHasOpenResultKind globals right
    IrredPred constraint -> typeHasOpenResultKind globals constraint
    _ -> False

finalizePred :: Pred -> TcM Pred
finalizePred = zonkPred >=> reclassifyIrreduciblePred >=> defaultPredKinds

zonkCoercion :: Coercion -> TcM Coercion
zonkCoercion coercion =
  case coercion of
    -- A coercion can name the evidence variable of another wanted
    -- equality, as the evidence of a split equality names the evidence of
    -- its parts (see 'Aihc.Tc.Solve.Equality.splitStuckEquality'). System
    -- FC does not bind these variables, thus follow each one to its proof.
    CoVar ev -> do
      maybeEvidence <- lookupEvidence ev
      case maybeEvidence of
        Just (EvCoercion proof) -> zonkCoercion proof
        _ -> pure (CoVar ev)
    GivenCo predicate -> GivenCo <$> finalizePred predicate
    Refl ty ->
      Refl <$> finalizeProofType ty
    -- A followed evidence variable can give a reflexive proof. Drop it
    -- from a symmetry or a transitivity, as the solver does when it
    -- composes proofs.
    Sym inner -> do
      inner' <- zonkCoercion inner
      pure (if reflexiveProof inner' then inner' else Sym inner')
    Trans left right -> do
      left' <- zonkCoercion left
      right' <- zonkCoercion right
      pure (composeFinal left' right')
    NthCo index proof -> NthCo index <$> zonkCoercion proof
    LeftCo proof -> LeftCo <$> zonkCoercion proof
    RightCo proof -> RightCo <$> zonkCoercion proof
    KindCo proof -> KindCo <$> zonkCoercion proof
    EvidenceCo predicate evidence -> EvidenceCo <$> finalizePred predicate <*> zonkEvTerm evidence
    AppCo function argument -> AppCo <$> zonkCoercion function <*> zonkCoercion argument
    FunCo domain range -> FunCo <$> zonkCoercion domain <*> zonkCoercion range
    ForAllCo tyVar body -> ForAllCo tyVar <$> zonkCoercion body
    TyConAppCo tyCon arguments coercions kindCoercions ->
      TyConAppCo tyCon <$> mapM zonkType arguments <*> mapM zonkCoercion coercions <*> mapM zonkCoercion kindCoercions
    AxiomInstCo name typeArgs ->
      AxiomInstCo name <$> mapM zonkType typeArgs

composeFinal :: Coercion -> Coercion -> Coercion
composeFinal left right
  | reflexiveProof left = right
  | reflexiveProof right = left
  | otherwise = Trans left right

-- | A proof of @t ~ t@ that has only reflexive parts. A congruence of a
-- constructor that keeps its kind arguments, at a use with no kind
-- arguments, cannot become one 'Refl', thus it stays a 'TyConAppCo' of
-- reflexive proofs.
reflexiveProof :: Coercion -> Bool
reflexiveProof proof =
  case proof of
    Refl {} -> True
    Sym inner -> reflexiveProof inner
    TyConAppCo _ _ argumentProofs kindProofs -> all reflexiveProof (argumentProofs <> kindProofs)
    AppCo function argument -> reflexiveProof function && reflexiveProof argument
    FunCo domain range -> reflexiveProof domain && reflexiveProof range
    _ -> False

rejectMeta :: String -> Maybe Unique -> TcM ()
rejectMeta context maybeMeta =
  case maybeMeta of
    Nothing ->
      pure ()
    Just {} ->
      abortTc ("internal type annotation error: unzonked meta-variable in " <> context)

firstMetaTcAnnotation :: TcAnnotation -> Maybe Unique
firstMetaTcAnnotation ann =
  firstMetaType (tcAnnType ann)
    <|> firstOf firstMetaType (tcAnnTypeArgs ann)
    <|> firstOf firstMetaEvTerm (tcAnnEvidenceTerms ann)
    <|> firstOf firstMetaEvTerm (tcAnnEvidenceBinders ann)
    <|> firstOf firstMetaType (tcAnnTermArgTypes ann)

firstMetaClassAnnotation :: TcClassAnnotation -> Maybe Unique
firstMetaClassAnnotation classAnnotation =
  firstOf (firstMetaType . TcTyVar) (tcClassKindTyVars classAnnotation)
    <|> firstOf (firstMetaType . tcDictBinderType) (tcClassSuperClasses classAnnotation)
    <|> firstOf firstMetaClassMethodAnnotation (tcClassMethods classAnnotation)
    <|> firstOf (firstMetaType . snd) (tcClassDefaultSignatures classAnnotation)
    <|> firstOf firstMetaTypeFamilyInstance (mapMaybe atiDefault (tcClassAssociatedTypes classAnnotation))

firstMetaClassMethodAnnotation :: TcClassMethodAnnotation -> Maybe Unique
firstMetaClassMethodAnnotation method =
  firstMetaType (tcClassMethodType method) <|> firstMetaType (tcClassMethodDictType method)

firstMetaDerivingPlan :: TcDerivingPlan -> Maybe Unique
firstMetaDerivingPlan plan =
  firstJusts
    ( map firstMetaType (tcDerivingHeadTypes plan)
        ++ maybe [] (map firstMetaDataConInfo . dtiConstructors) (tcDerivingDataType plan)
        ++ map firstMetaClassMethodAnnotation (tcDerivingClassMethods plan)
        ++ map firstMetaDictBinderAnnotation (tcDerivingClassSuperClasses plan)
        ++ concatMap (map firstMetaPred . snd) (tcDerivingDefaultSignatures plan)
        ++ [firstMetaDerivingStrategy (tcDerivingStrategy plan), firstMetaDerivingContext (tcDerivingContext plan)]
    )

firstMetaDerivingStrategy :: TcDerivingStrategy -> Maybe Unique
firstMetaDerivingStrategy strategy =
  case strategy of
    TcDerivingVia viaType -> firstMetaType viaType
    _ -> Nothing

firstMetaDerivingContext :: TcDerivingContext -> Maybe Unique
firstMetaDerivingContext context =
  case context of
    TcDerivingInferContext -> Nothing
    TcDerivingExplicitContext predicates -> firstOf firstMetaPred predicates

firstMetaInstanceAnnotation :: TcInstanceAnnotation -> Maybe Unique
firstMetaInstanceAnnotation ann =
  firstJusts
    ( firstMetaType (tcInstanceDictType ann)
        : map firstMetaType (tcInstanceHeadTypes ann)
        ++ map firstMetaDictBinderAnnotation (tcInstanceClassSuperClasses ann)
        ++ map (firstMetaType . tcClassMethodType) (tcInstanceClassMethods ann)
        ++ map firstMetaDictBinderAnnotation (tcInstanceContextDicts ann)
        ++ [ firstMetaDictBinderAnnotation superClass <|> firstMetaEvTerm evidence
           | (superClass, evidence) <- tcInstanceSuperClasses ann
           ]
        ++ concatMap (map firstMetaEvTerm . snd) (tcInstanceDefaultMethodEvidence ann)
        ++ concatMap (map firstMetaType . snd) (tcInstanceDefaultMethodTypes ann)
        ++ map firstMetaTypeFamilyInstance (tcInstanceAssociatedTypes ann)
        ++ [firstMetaCoerced body | Just body <- [tcInstanceCoerced ann]]
    )

firstMetaMethodCast :: TcMethodCast -> Maybe Unique
firstMetaMethodCast cast =
  case cast of
    TcMethodProof proof -> firstMetaCoercion proof
    TcMethodCoercible source target -> firstMetaType source <|> firstMetaType target

firstMetaCoerced :: TcCoercedInstance -> Maybe Unique
firstMetaCoerced body =
  firstJusts
    ( map firstMetaType (tcCoercedHeadTypes body <> tcCoercedFieldTypes body)
        ++ [firstMetaEvTerm evidence | Just evidence <- [tcCoercedEvidence body]]
        ++ [firstMetaCoercion proof | Just proof <- [tcCoercedDictionaryCast body]]
        ++ [ firstMetaMethodCast (tcCoercedMethodCast method)
               <|> firstOf (firstMetaType . tvKind) (tcCoercedMethodTyVars method)
               <|> firstOf firstMetaPred (tcCoercedMethodPredicates method)
               <|> firstJusts [firstMetaCoercion proof | Just proof <- tcCoercedMethodPredicateCasts method]
               <|> firstOf firstMetaType (concat (tcCoercedMethodSelectorTypes method))
           | method <- tcCoercedMethods body
           ]
    )

firstMetaDictBinderAnnotation :: TcDictBinderAnnotation -> Maybe Unique
firstMetaDictBinderAnnotation ann =
  firstOf firstMetaType (tcDictBinderArgs ann) <|> firstMetaType (tcDictBinderType ann)

firstMetaDataFamilyInstance :: DataFamilyInstanceInfo -> Maybe Unique
firstMetaDataFamilyInstance info =
  firstMetaType (dfiiFamilyType info) <|> firstOf firstMetaDataConInfo (dfiiConstructors info)

firstMetaTypeFamilyInstance :: TypeFamilyInstanceInfo -> Maybe Unique
firstMetaTypeFamilyInstance info =
  firstMetaType (tfiiLeft info) <|> firstMetaType (tfiiRight info)

firstMetaDataConInfo :: DataConInfo -> Maybe Unique
firstMetaDataConInfo info =
  firstJusts
    ( map firstMetaPred (dciTheta info)
        ++ map firstMetaField (dciFields info)
        ++ [firstMetaType (dciResTy info)]
    )

firstMetaField :: DataConFieldInfo -> Maybe Unique
firstMetaField field =
  firstMetaType (dcfiType field) <|> firstMetaFieldRep (dcfiRep field)

firstMetaFieldRep :: FieldRep -> Maybe Unique
firstMetaFieldRep rep =
  case rep of
    RepStored ty _ -> firstMetaType ty
    RepUnpack _ leaves -> firstOf firstMetaFieldRep leaves
    RepCast _ arguments inner ->
      firstOf firstMetaType arguments <|> firstMetaFieldRep inner

firstMetaEvTerm :: EvTerm -> Maybe Unique
firstMetaEvTerm evTerm =
  case evTerm of
    EvVarTerm {} ->
      Nothing
    EvGiven pred' ->
      firstMetaPred pred'
    EvDict _ _ typeArgs evidence ->
      firstOf firstMetaType typeArgs <|> firstOf firstMetaEvTerm evidence
    EvCoercible _ left right ->
      firstMetaType left <|> firstMetaType right
    EvWithDict _ arguments fieldType _ targetArguments proof ->
      firstJusts (map firstMetaType (fieldType : arguments ++ targetArguments)) <|> firstMetaCoercion proof
    EvEqualityDict _ left right proof ->
      firstMetaType left <|> firstMetaType right <|> firstMetaCoercion proof
    EvCoercion coercion ->
      firstMetaCoercion coercion
    EvSuperClass evidence _ sourcePredicate fieldTypes _ ->
      firstMetaEvTerm evidence <|> firstMetaPred sourcePredicate <|> firstOf firstMetaType fieldTypes
    EvCast evidence coercion ->
      firstMetaEvTerm evidence <|> firstMetaCoercion coercion
    EvTypeable _ ty _ kindArguments arguments ->
      firstMetaType ty <|> firstJusts [firstMetaType kind <|> firstMetaEvTerm evidence | (kind, evidence) <- kindArguments] <|> firstOf firstMetaEvTerm arguments
    EvTypeableLiteral _ ty _ _ evidence ->
      firstMetaType ty <|> firstMetaEvTerm evidence
    EvTypeableApp _ function argument functionEvidence argumentEvidence ->
      firstMetaType function <|> firstMetaType argument <|> firstMetaEvTerm functionEvidence <|> firstMetaEvTerm argumentEvidence
    EvTypeLit _ ty _ ->
      firstMetaType ty
    EvHasField _ arguments recordType fieldType _ _ ->
      firstOf firstMetaType (recordType : fieldType : arguments)
    EvTypeLam variable body ->
      firstMetaType (tvKind variable) <|> firstMetaEvTerm body
    EvDictLam predicate binderType body ->
      firstMetaPred predicate <|> firstMetaType binderType <|> firstMetaEvTerm body
    EvTypeApp function argument ->
      firstMetaEvTerm function <|> firstMetaType argument
    EvDictApp function argument ->
      firstMetaEvTerm function <|> firstMetaEvTerm argument
    EvRecursive predicate dictionaryType body ->
      firstMetaPred predicate <|> firstMetaType dictionaryType <|> firstMetaEvTerm body
    EvRecursiveGroup bindings body ->
      firstJusts [firstMetaPred predicate <|> firstMetaType dictionaryType <|> firstMetaEvTerm dictionary | (predicate, dictionaryType, dictionary) <- bindings]
        <|> firstMetaEvTerm body
    EvCallStackPush _ _ _ parent ->
      firstMetaEvTerm parent
    EvCallStackEmpty {} ->
      Nothing
    EvExceptionContextEmpty {} ->
      Nothing

firstMetaCoercion :: Coercion -> Maybe Unique
firstMetaCoercion coercion =
  case coercion of
    CoVar {} ->
      Nothing
    GivenCo predicate -> firstMetaPred predicate
    Refl ty ->
      firstMetaType ty
    Sym inner ->
      firstMetaCoercion inner
    Trans left right ->
      firstMetaCoercion left <|> firstMetaCoercion right
    NthCo _ proof -> firstMetaCoercion proof
    LeftCo proof -> firstMetaCoercion proof
    RightCo proof -> firstMetaCoercion proof
    KindCo proof -> firstMetaCoercion proof
    EvidenceCo predicate evidence -> firstMetaPred predicate <|> firstMetaEvTerm evidence
    AppCo function argument -> firstMetaCoercion function <|> firstMetaCoercion argument
    FunCo domain range -> firstMetaCoercion domain <|> firstMetaCoercion range
    ForAllCo _ body -> firstMetaCoercion body
    TyConAppCo _ arguments coercions kindCoercions ->
      firstOf firstMetaType arguments <|> firstOf firstMetaCoercion coercions <|> firstOf firstMetaCoercion kindCoercions
    AxiomInstCo _ typeArgs ->
      firstOf firstMetaType typeArgs

firstMetaPred :: Pred -> Maybe Unique
firstMetaPred pred' =
  case pred' of
    ClassPred _ args ->
      firstOf firstMetaType args
    EqPred left right ->
      firstMetaType left <|> firstMetaType right
    IParamPred _ payload ->
      firstMetaType payload
    IrredPred constraint ->
      firstMetaType constraint
    QuantifiedPred variables antecedents consequent ->
      firstOf (firstMetaType . tvKind) variables
        <|> firstOf firstMetaPred antecedents
        <|> firstMetaPred consequent

firstMetaType :: TcType -> Maybe Unique
firstMetaType ty =
  case ty of
    TcMetaTv meta ->
      Just meta
    TcArrowTy ->
      Nothing
    TcTyLit {} ->
      Nothing
    TcTyVar {} ->
      Nothing
    TcTyConApp _ kindArgs args ->
      firstOf firstMetaType kindArgs <|> firstOf firstMetaType args
    TcKindedTyCon _ kindArgs ->
      firstOf firstMetaType kindArgs
    TcFunTy left right ->
      firstMetaType left <|> firstMetaType right
    TcForAllTy _ body ->
      firstMetaType body
    TcQualTy preds body ->
      firstOf firstMetaPred preds <|> firstMetaType body
    TcAppTy fun arg ->
      firstMetaType fun <|> firstMetaType arg

-- | The first result of a function in a list. The checks of the finalized
-- types use this function, because it does not make a list of the results.
firstOf :: (a -> Maybe b) -> [a] -> Maybe b
firstOf find = go
  where
    go values =
      case values of
        [] -> Nothing
        value : rest ->
          case find value of
            Nothing -> go rest
            found -> found

firstJusts :: [Maybe a] -> Maybe a
firstJusts [] = Nothing
firstJusts (Nothing : rest) = firstJusts rest
firstJusts (Just value : _) = Just value
