{-# LANGUAGE OverloadedStrings #-}

-- | The conversion of the occurrences of variables, operators and fields.
module Aihc.Fc.Desugar.Value.Occurrence
  ( patSynHelperKey,
    applyWrapper,
    requiredSyntaxAnnotation,
    desugarInfixOperator,
    desugarFieldSelection,
    desugarGetFieldProjection,
    sectionArgumentType,
    desugarVariable,
    familyConstructorData,
    desugarCastMethod,
  )
where

import Aihc.Fc.Desugar.Value.Monad (Dictionary (..), ValueM, ValueState (..), constructorInfo, convertCheckedType, convertTypeBinders, failValue, familyConstructorOf, freshBinder, lookupBindingType, nameTermKey, newtypeConstructorOf, patSynOf, peelConstraints, peelForAlls, requiredNameTermKey, resolvedTermName, tupleConstructorText, withTypeVariables)
import Aihc.Fc.Desugar.Value.Evidence (castByName, desugarEvidence, freshDictionaryBinder, nameCastProof, withAlternativeScope, withCoercion)
import Aihc.Fc.Desugar.Value.Reference (desugarResolvedOccurrence, desugarTermReference, seqTermArgumentTypes)
import Aihc.Fc.Desugar.Value.Literal (syntaxResolved)
import Aihc.Fc.Desugar.Value.Constructor (constructorNeedsWrapper, convertOccurrenceTypeArguments, desugarFamilyConstructor, desugarNewtypeConstructor, desugarUnpackConstructor)
import Aihc.Fc.Desugar.Value.Pattern (nameAnnotation, patSynHelperName)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..), Resolved (..))
import Aihc.Tc (DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), PatSynInfo (..))
import Aihc.Tc.Annotations
  ( TcAnnotation (..),
    TcCastAnnotation (..),
    TcWrapper (..),
    typeAnnotation,
  )
import Aihc.Tc.Evidence qualified as Ev
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcModuleIdentity (..), TcType (..), TypeScheme (..), tyConModuleName, tyConPackageId)
import Control.Monad.Trans.State.Strict (gets)
import Data.Text (Text)
import Data.Text qualified as T

patSynHelperKey :: TcModuleIdentity -> Text -> PatSynInfo -> Entity
patSynHelperKey (TcModuleIdentity package moduleName') prefix info = GlobalTerm package moduleName' (patSynHelperName prefix info)

-- | Apply a wrapper of the type checker to an expression. The action
-- gives the expression. It runs in the scope of the type variables and
-- the dictionaries that the wrapper binds around it.
--
-- Adjacent type lambdas and evidence lambdas are one abstraction:
-- @/\as. \gs -> e@. They have one evidence scope, as the abstraction of
-- an expression that is checked against a polytype has. Then the evidence
-- in @e@ can use the givens @gs@.
applyWrapper :: TcWrapper -> ValueM Expr -> ValueM Expr
applyWrapper = go . steps
  where
    -- The parts of a composition, with the part that is applied last
    -- first.
    steps wrapper = case wrapper of
      WpHole -> []
      WpCompose outer inner -> steps outer <> steps inner
      _ -> [wrapper]
    go items hole =
      case items of
        [] -> hole
        WpTyLam {} : _ -> abstraction items hole
        WpEvLam {} : _ -> abstraction items hole
        WpTyApp ty : rest -> do
          expression <- go rest hole
          ExTyApp expression <$> convertCheckedType ty
        WpEvApp term : rest -> do
          expression <- go rest hole
          ExApp expression <$> desugarEvidence term
        -- A cast with no proof changes nothing.
        WpCast (TcCastAnnotation Nothing _) : rest -> go rest hole
        WpCast (TcCastAnnotation (Just proof) _) : rest -> do
          expression <- go rest hole
          withCoercion proof (pure . ExCast expression)
        WpFun binderType argument result : rest -> do
          binder <- freshBinder "eta" binderType
          ExLam binder <$> applyWrapper result (ExApp <$> go rest hole <*> applyWrapper argument (pure (ExVar (binderName binder))))
        -- 'steps' gives no hole and no composition.
        WpHole : rest -> go rest hole
        WpCompose outer inner : rest -> go (steps outer <> steps inner <> rest) hole
    abstraction items hole = do
      let (typeLambdas, afterTypes) = span isTypeLambda items
          (evidenceLambdas, rest) = span isEvidenceLambda afterTypes
          typeBinders = [binder | WpTyLam binder <- typeLambdas]
          evidencePredicates = [predicate | WpEvLam (Ev.EvGiven predicate) <- evidenceLambdas]
      evidenceBinders <- mapM freshDictionaryBinder evidencePredicates
      body <-
        withTypeVariables typeBinders $
          withAlternativeScope (not (null typeBinders)) (zipWith Dictionary evidencePredicates evidenceBinders) $
            go rest hole
      typeBinders' <- convertTypeBinders typeBinders
      pure (foldr ExTyLam (foldr ExLam body evidenceBinders) typeBinders')
    isTypeLambda item = case item of
      WpTyLam {} -> True
      _ -> False
    isEvidenceLambda item = case item of
      WpEvLam {} -> True
      _ -> False

-- | The checked annotation of a syntax name. The type checker gives one
-- to each syntax name of a method that it checks.
requiredSyntaxAnnotation :: Syn.Name -> ValueM TcAnnotation
requiredSyntaxAnnotation name =
  maybe
    (failValue ("syntax name " <> T.unpack (Syn.nameText name) <> " has no checked type"))
    pure
    (nameAnnotation name)

-- | A section operator can carry the cast that a given equality proves.
-- The type checker puts the cast on the operator name, because the
-- section has no expression node for the operator.
desugarInfixOperator :: Syn.Name -> ValueM Expr
desugarInfixOperator operator =
  case nameCastProof operator of
    Just proof -> do
      operator' <- desugarUncastInfixOperator operator
      withCoercion proof (pure . ExCast operator')
    Nothing -> desugarUncastInfixOperator operator

-- | An infix operator is a variable or a constructor. Thus it has the same
-- desugaring as a prefix occurrence. A data-family constructor then gets
-- the cast from its representation type to the family type.
desugarUncastInfixOperator :: Syn.Name -> ValueM Expr
desugarUncastInfixOperator operator = desugarVariable (nameAnnotation operator) operator

-- | The getField occurrence that selects one field of record dot syntax.
-- The type checker puts the occurrence annotation and the cast on the field
-- name.
desugarFieldSelection :: Resolved -> Syn.Name -> ValueM Expr
desugarFieldSelection resolution field =
  case nameAnnotation field of
    Just annotation -> castByName field =<< desugarResolvedOccurrence annotation resolution
    Nothing -> failValue ("record dot field " <> T.unpack (Syn.nameText field) <> " has no checked getField occurrence")

-- | A record dot projection such as @(.x.y)@ is the function
-- @\\r -> getField \@"y" (getField \@"x" r)@.
desugarGetFieldProjection :: TcAnnotation -> Resolved -> [Syn.Name] -> ValueM Expr
desugarGetFieldProjection annotation resolution fields = do
  binder <- freshBinder "_record" =<< sectionArgumentType annotation
  selections <- mapM (desugarFieldSelection resolution) fields
  pure (ExLam binder (foldl (flip ExApp) (ExVar (binderName binder)) selections))

sectionArgumentType :: TcAnnotation -> ValueM TcType
sectionArgumentType annotation =
  case tcAnnTermArgTypes annotation of
    [argumentType] -> pure argumentType
    argumentTypes -> failValue ("operator section has " <> show (length argumentTypes) <> " checked argument types")

desugarVariable :: Maybe TcAnnotation -> Syn.Name -> ValueM Expr
desugarVariable maybeAnnotation name = do
  maybeFamily <- familyConstructorData name
  maybeNewtype <- newtypeConstructorData name
  maybeInfo <- constructorForName name
  needsWrapper <- maybe (pure False) constructorNeedsWrapper maybeInfo
  case (maybeFamily, maybeNewtype, needsWrapper, maybeInfo) of
    (Just info, _, _, _) -> do
      annotation <- constructorAnnotation
      desugarFamilyConstructor name annotation info
    (_, Just dataType, _, _) -> do
      annotation <- constructorAnnotation
      desugarNewtypeConstructor annotation dataType
    (_, _, True, Just info) -> do
      annotation <- constructorAnnotation
      desugarUnpackConstructor name annotation info Nothing
    _ -> do
      sourceVariable <- resolvedTermName name
      variable <- patSynBuilderName sourceVariable
      voidArgument <- patSynBuilderVoidArgument sourceVariable
      reference <- case maybeAnnotation of
        Nothing -> desugarTermReference variable [] [] []
        Just annotation -> do
          let inferredTypes = tcAnnTypeArgs annotation
          types <- convertOccurrenceTypeArguments name inferredTypes
          evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
          desugarTermReference variable types evidence (seqTermArgumentTypes annotation)
      pure (maybe reference (ExApp reference) voidArgument)
  where
    constructorAnnotation =
      case maybeAnnotation of
        Just value -> pure value
        Nothing -> do
          constructorType <- lookupBindingType =<< requiredNameTermKey name
          pure (typeAnnotation constructorType)

-- | An expression use of a bidirectional pattern synonym refers to its
-- builder.
patSynBuilderName :: Name -> ValueM Name
patSynBuilderName variable =
  case nameOrigin variable of
    OriginTop package moduleName' -> do
      facts <- gets vsFacts
      pure $
        case patSynOf (GlobalTerm package moduleName' (nameText variable)) facts of
          Just info -> variable {nameText = patSynHelperName "$b" info, nameSort = SortValue}
          Nothing -> variable
    _ -> pure variable

-- | The unit that the builder of a pattern synonym with no arguments and
-- an unlifted type takes (see 'Aihc.Tc.Generate.Decl.tcPatSynDecl'). The
-- builder's own type gives the unit type, so the call follows the
-- declaration.
patSynBuilderVoidArgument :: Name -> ValueM (Maybe Expr)
patSynBuilderVoidArgument variable =
  case nameOrigin variable of
    OriginTop package moduleName' -> do
      facts <- gets vsFacts
      case patSynOf (GlobalTerm package moduleName' (nameText variable)) facts of
        Just info
          | psiArity info == 0 -> do
              builderType <- lookupBindingType (patSynHelperKey (psiOrigin info) "$b" info)
              let (_, qualified) = peelForAlls builderType
                  (_, body) = peelConstraints qualified
                  ForAll _ _ synonymBody = psiScheme info
              case body of
                TcFunTy (TcTyCon unitTyCon []) _
                  | not (isFunctionType synonymBody) ->
                      pure (Just (ExVar (Name (tupleConstructorText Syn.Boxed 0) SortDataConstructor (OriginTop (tyConPackageId unitTyCon) (tyConModuleName unitTyCon)))))
                _ -> pure Nothing
        _ -> pure Nothing
    _ -> pure Nothing
  where
    isFunctionType ty =
      case ty of
        TcFunTy {} -> True
        TcForAllTy _ inner -> isFunctionType inner
        TcQualTy _ inner -> isFunctionType inner
        _ -> False

-- | The data constructor a name denotes, when the name has an origin.
constructorForName :: Syn.Name -> ValueM (Maybe DataConInfo)
constructorForName name =
  case nameTermKey name of
    Just (GlobalTerm package moduleName' text) -> constructorInfo package moduleName' text
    _ -> pure Nothing

newtypeConstructorData :: Syn.Name -> ValueM (Maybe DataTypeInfo)
newtypeConstructorData name = do
  facts <- gets vsFacts
  pure (nameTermKey name >>= (`newtypeConstructorOf` facts))

familyConstructorData :: Syn.Name -> ValueM (Maybe DataFamilyInstanceInfo)
familyConstructorData name = do
  facts <- gets vsFacts
  pure (nameTermKey name >>= (`familyConstructorOf` facts))

-- | A checked syntax method, cast onto the type that the syntax uses it at
-- when a given equality made it fit. The type checker puts the cast on the
-- method name. Examples are the methods of a @do@ statement and the
-- @fromListN@ method of an overloaded list.
desugarCastMethod :: Syn.Name -> ValueM Expr
desugarCastMethod name = do
  annotation <- requiredSyntaxAnnotation name
  resolution <- maybe (failValue ("syntax method " <> T.unpack (Syn.nameText name) <> " has no resolution")) pure (syntaxResolved name)
  castByName name =<< desugarResolvedOccurrence annotation resolution
