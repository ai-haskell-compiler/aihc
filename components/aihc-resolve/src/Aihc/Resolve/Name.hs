{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The resolution of the uses and the definitions of names.
module Aihc.Resolve.Name
  ( TermDefinition,
    resolvedNameTarget,
    openStaticOperandMessage,
    resolveTermDefinitionAt,
    resolveUnqualifiedNameTo,
    resolveNameTo,
    nameWithResult,
    resolveTermUse,
    resolveTermUseTo,
    currentTermUse,
    resolveTermUseAtName,
    resolveFieldLabelAtName,
    fieldOnlyCandidates,
    resolveFieldEntityAtName,
    resolveInfixChain,
    flattenInfixExpr,
    flattenInfixPattern,
    resolveTypeConstructorUse,
    typePromotionNamespace,
    resolveTypeUseAtName,
    resolveScopedTypeVariableUse,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Infix
import Aihc.Resolve.Monad
import Aihc.Resolve.Scope
import Aihc.Resolve.Span
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.FromParser
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

type TermDefinition = UnqualifiedName -> Maybe Resolution

-- | The entity of a resolved name occurrence, if it resolved.
resolvedNameTarget :: R.Name -> Maybe Entity
resolvedNameTarget name = resolutionTarget <$> (resolvedOf =<< R.nameResolution name)

-- | The message for a local variable that is not closed in the operand of
-- a @static@ form.
openStaticOperandMessage :: Text -> String
openStaticOperandMessage name =
  "the operand of a static form must be closed, but it uses the local variable " <> T.unpack name

resolveTermDefinitionAt :: Maybe SourceSpan -> TermDefinition -> UnqualifiedName -> ResolveM R.UnqualifiedName
resolveTermDefinitionAt span' termDefinition name =
  case termDefinition name of
    Just resolved ->
      resolveUnqualifiedNameTo (spanStartNameSpan span' (unqualifiedNameOccurrence name)) ResolutionNamespaceTerm resolved name
    Nothing -> pure (fromParserUnqualifiedName name)

resolveUnqualifiedNameTo :: Maybe SourceSpan -> ResolutionNamespace -> Resolution -> UnqualifiedName -> ResolveM R.UnqualifiedName
resolveUnqualifiedNameTo span' namespace resolved (UnqualifiedName nameForm !text nameSpan) =
  case decodeExactText text of
    Nothing -> named text Nothing
    exact@(Just global) -> named (globalNameText global) exact
  where
    -- One step makes the full copy, because the copy of a name without its
    -- resolution would be one more object for each name.
    named occurrence exact =
      withResolution span' (IdentifierNamed occurrence) namespace resolved $
        \result -> R.UnqualifiedName nameForm occurrence nameSpan exact (Just result)

resolveNameTo :: Maybe SourceSpan -> ResolutionNamespace -> Resolution -> Name -> ResolveM R.Name
resolveNameTo span' namespace resolved (Name qualifier nameForm !text nameSpan) =
  case decodeExactText text of
    Nothing -> named text Nothing
    exact@(Just global) -> named (globalNameText global) exact
  where
    -- See 'resolveUnqualifiedNameTo'.
    named occurrence exact =
      withResolution span' (IdentifierNamed occurrence) namespace resolved $
        \result -> R.Name qualifier nameForm occurrence nameSpan exact (Just result)

-- | A name occurrence with its resolution result.
nameWithResult :: Name -> ResolutionResult -> R.Name
nameWithResult name result =
  (fromParserName name) {R.nameResolution = Just result}

resolveTermUse :: Name -> ResolveM R.Name
resolveTermUse name = do
  target <- currentTermUse name
  resolveTermUseTo target name

-- | 'resolveTermUse' for a name with a known resolution in the scope.
resolveTermUseTo :: Resolution -> Name -> ResolveM R.Name
resolveTermUseTo target name = do
  sp <- currentSpan
  resolved <- closedTermUse sp name target
  resolveNameTo sp ResolutionNamespaceTerm resolved name

-- | Refuse a use of a local binder from outside the operand of the
-- innermost @static@ form. Also refuse a use, in the arrow of a command,
-- of a local binder of the @proc@ expression.
closedTermUse :: Maybe SourceSpan -> Name -> Resolution -> ResolveM Resolution
closedTermUse span' name resolved =
  case resolved of
    Found (EntityLocal localId) -> do
      restricted <- localUsesRestricted
      if restricted then localUse localId else pure resolved
    _ -> pure resolved
  where
    localUse localId = do
      outside <- isStaticOuterLocal localId
      commandLocal <- isCommandLocal (nameOccurrence name) localId
      -- A closed binder from outside the operand is permitted.
      use <- if outside then staticLocalUse span' localId else pure StaticLocalClosed
      pure $
        case use of
          StaticLocalOpen -> NotFound (openStaticOperandMessage (nameOccurrence name))
          _
            | commandLocal -> NotFound ("the arrow of a command cannot use the variable " <> T.unpack (nameOccurrence name) <> ", because the proc expression binds it")
            | otherwise -> resolved

-- | The resolution of a term occurrence: the term of its exact mark, or the
-- term that the scope gives for its name. See 'exactName'.
currentTermUse :: Name -> ResolveM Resolution
currentTermUse name =
  direct $ \() -> case exactName name of
    -- The occurrence of a name without a mark is its full text.
    Nothing -> lookupCurrentTerm (nameQualifier name) (nameText name)
    Just global
      | globalNameNamespace global == ResolutionNamespaceTerm -> pure (Found (EntityGlobal global))
      | otherwise -> lookupCurrentTerm (nameQualifier name) (nameOccurrence name)

-- | The span of the token of a name. A name without a span takes the start
-- of the syntax around it, which has the given span.
nameTokenSpan :: Maybe SourceSpan -> Name -> Maybe SourceSpan
nameTokenSpan enclosing name =
  case knownSourceSpan (nameSourceSpan name) of
    Nothing -> spanStartNameSpan enclosing (nameOccurrence name)
    known -> known

-- | Resolve a term name that has its own place in the source, such as an
-- infix operator. The parser gives the name the span of its token. A name
-- without a span takes the start of the enclosing syntax.
resolveTermUseAtName :: Name -> ResolveM R.Name
resolveTermUseAtName name = do
  sp <- currentSpan
  let !nameSpan = nameTokenSpan sp name
  target <- currentTermUse name
  resolved <- closedTermUse nameSpan name target
  resolveNameTo nameSpan ResolutionNamespaceTerm resolved name

-- | Resolve the label of a record field in a record update. A field
-- without a selector function has no term with its label, so the label
-- names it before any term. A local binder cannot be a field, thus the
-- label skips the local binders, as in GHC. For example, the label in
-- @g s\@S { f } = s { f = f }@ names the field and not the pun binder.
--
-- With DuplicateRecordFields, two imported or declared record types can
-- give a label two selectors. GHC then selects the field from the type of
-- the record, as the @_code@ of @go x\@(ResponseError ..) = x { _code = ..
-- }@ in lsp-types, where an import also gives the @_code@ field of
-- @Diagnostic@. The label then gets no resolution, and the type checker
-- selects the data type from the type of the record.
--
-- The same rule applies to two fields that modules declare with
-- NoFieldSelectors. The @value@ fields of @TxOut@ and @SigInput@ in
-- haskoin-core are an example. The resolver does not select one of them.
resolveFieldLabelAtName :: Name -> ResolveM R.Name
resolveFieldLabelAtName name = do
  scope <- currentScope
  info <- currentModuleInfo
  case fieldOnlyCandidates scope name of
    [] -> do
      moduleScope' <- currentModuleScope
      if DuplicateRecordFields `elem` moduleInfoExtensions info && ambiguousTermName moduleScope' name
        then pure (fromParserName name)
        else withScope moduleScope' (resolveTermUseAtName name)
    candidates@((_, entity) : _)
      | all ((== entity) . snd) candidates -> resolveFieldEntityAtName name entity
      | otherwise -> pure (fromParserName name)

-- | Whether a term name can name more than one entity of a scope.
ambiguousTermName :: Scope -> Name -> Bool
ambiguousTermName scope name =
  case nameQualifier name of
    Nothing -> ambiguousIn scope
    Just qualifier -> maybe False ambiguousIn (Map.lookup qualifier (scopeQualifiedModules scope))
  where
    ambiguousIn names = maybe False ((> 1) . Set.size) (Map.lookup (nameOccurrence name) (scopeTermConflicts names))

-- | The fields with the label of a name that modules declare with
-- NoFieldSelectors. A qualified name looks in the scope of its qualifier.
fieldOnlyCandidates :: Scope -> Name -> [(Text, Entity)]
fieldOnlyCandidates scope name =
  case nameQualifier name of
    Nothing -> lookupFieldOnlyCandidates (nameOccurrence name) scope
    Just qualifier -> maybe [] (lookupFieldOnlyCandidates (nameOccurrence name)) (Map.lookup qualifier (scopeQualifiedModules scope))

-- | Resolve a record field label to a field that the scope gives.
resolveFieldEntityAtName :: Name -> Entity -> ResolveM R.Name
resolveFieldEntityAtName name entity = do
  sp <- currentSpan
  let !nameSpan = nameTokenSpan sp name
  resolveNameTo nameSpan ResolutionNamespaceTerm (Found entity) name

-- | Check fixities before resolving the operators. Each operator gets one
-- resolution. An ambiguous chain keeps its left-nested tree and marks the
-- selected operator.
resolveInfixChain :: (a -> R.Name -> a -> a) -> InfixChain Name a -> ResolveM a
-- Most chains have one operator, and its fixity does not change the tree.
resolveInfixChain build (InfixChain left [(op, right)]) =
  (\name -> build left name right) <$> resolveTermUseAtName op
resolveInfixChain build chain = do
  scope <- currentScope
  ambient <- currentSpan
  let ops = prepareInfix (resolveFixityName scope) chain
  case ambiguousInfixOp ops of
    Nothing -> rebuildInfix build <$> traverseOperators resolveOperator ops
    Just ambiguous ->
      buildLeftInfix build <$> traverseOperators (resolveAmbiguousOperator ambient ambiguous) ops
  where
    resolveOperator op = do
      name <- resolveTermUseAtName (resolvedInfixName op)
      pure op {resolvedInfixName = name}
    resolveAmbiguousOperator ambient ambiguous op
      | resolvedInfixIndex op == resolvedInfixIndex ambiguous =
          ambiguousFixityName ambient (resolvedInfixName op)
      | otherwise = resolveTermUseAtName (resolvedInfixName op)

ambiguousFixityName :: Maybe SourceSpan -> Name -> ResolveM R.Name
ambiguousFixityName ambient name = do
  result <-
    resolution
      (knownSourceSpan (nameSourceSpan name) <|> spanStartNameSpan ambient (nameOccurrence name))
      (IdentifierNamed (nameOccurrence name))
      ResolutionNamespaceTerm
      (NotFound "ambiguous fixity")
  pure (nameWithResult name result)

flattenInfixExpr :: Expr -> InfixChain Name Expr
flattenInfixExpr = flattenInfix split
  where
    split (EInfix left op right) = Just (left, op, right)
    split _ = Nothing

flattenInfixPattern :: Pattern -> InfixChain Name Pattern
flattenInfixPattern = flattenInfix split
  where
    split (PInfix left op right) = Just (left, op, right)
    split _ = Nothing

resolveTypeConstructorUse :: TypePromotion -> Name -> ResolveM R.Name
resolveTypeConstructorUse promotion name =
  direct $ \() -> case promotion of
    Unpromoted ->
      case exactName name of
        -- The occurrence of a name without a mark is its full text.
        Nothing -> lookupCurrentType (nameQualifier name) (nameText name) >>= resolveUnpromoted
        Just global -> case globalNameNamespace global of
          -- A splice can give a data constructor with no promotion mark, as
          -- singletons-th does for @SBox (Box n)@. As in GHC, the
          -- constructor of its exact mark is the use, also if a type has
          -- the same name.
          ResolutionNamespaceTerm -> do
            sp <- currentSpan
            resolveNameTo sp ResolutionNamespaceTerm (Found (EntityGlobal global)) name
          ResolutionNamespaceType -> resolveUnpromoted (Found (EntityGlobal global))
          ResolutionNamespaceModule -> lookupCurrentType (nameQualifier name) (nameOccurrence name) >>= resolveUnpromoted
    -- A promoted constructor of a splice result has an exact mark.
    Promoted -> do
      sp <- currentSpan
      target <- currentTermUse name
      resolveNameTo sp ResolutionNamespaceTerm target name
  where
    resolveUnpromoted target = do
      sp <- currentSpan
      info <- currentModuleInfo
      case target of
        unresolved@(NotFound _)
          | DataKinds `elem` moduleInfoExtensions info -> do
              promoted <- currentTermUse name
              case promoted of
                NotFound _ -> resolveNameTo sp ResolutionNamespaceType unresolved name
                resolved -> resolveNameTo sp ResolutionNamespaceTerm resolved name
        -- A constructor of a type data declaration is a type name with an
        -- entity of the term namespace. Its use is a promoted constructor.
        resolved@(Found (EntityGlobal global))
          | globalNameNamespace global == ResolutionNamespaceTerm ->
              resolveNameTo sp ResolutionNamespaceTerm resolved name
        resolved -> resolveNameTo sp ResolutionNamespaceType resolved name

typePromotionNamespace :: TypePromotion -> ResolutionNamespace
typePromotionNamespace promotion =
  case promotion of
    Unpromoted -> ResolutionNamespaceType
    Promoted -> ResolutionNamespaceTerm

resolveTypeUseAtName :: Name -> ResolveM R.Name
resolveTypeUseAtName name = do
  sp <- currentSpan
  let !nameSpan = nameTokenSpan sp name
  target <- lookupCurrentType (nameQualifier name) (nameOccurrence name)
  resolveNameTo nameSpan ResolutionNamespaceType target name

resolveScopedTypeVariableUse :: UnqualifiedName -> ResolveM R.UnqualifiedName
resolveScopedTypeVariableUse name = do
  sp <- currentSpan
  resolved <- lookupCurrentType Nothing (unqualifiedNameOccurrence name)
  -- A type variable the scope does not know is left alone: the binder that
  -- would give it a meaning may be implicit, so this is no error.
  case resolved of
    NotFound _ -> pure (fromParserUnqualifiedName name)
    _ -> resolveUnqualifiedNameTo sp ResolutionNamespaceType resolved name
