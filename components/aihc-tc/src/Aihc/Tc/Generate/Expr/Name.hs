{-# LANGUAGE OverloadedStrings #-}

-- | The types of names, literals, and the methods that the syntax uses.
module Aihc.Tc.Generate.Expr.Name
  ( literalResult,
    inferVar,
    inferImplicitParam,
    inferOperator,
    inferNameOccurrence,
    inferOverloadedLiteral,
    inferPrimitiveLiteral,
    primitiveLiteralTypeName,
    setLiteralTc,
    instantiateExprAt,
    annotatePendingName,
    annotateOperatorCast,
    recordConApplication,
    isVariableLabel,
    inferGetFieldProjection,
    inferFieldSelection,
    inferOverloadedLabel,
    checkSyntaxMethod,
    instantiateListConstructor,
    resolvedListTyCon,
  )
where

import Aihc.Resolve (Resolved (..))
import Aihc.Tc.Annotations (TcAnnotated (..), TcAnnotation (..), pendingAnnotation)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..), PatSynDirection (..), PatSynInfo (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (EvVar)
import Aihc.Tc.Generate.Expr.Subsume (atSpan, instantiateSigmaType)
import Aihc.Tc.Generate.Record (lookupRecordHead, orderRecordFields)
import Aihc.Tc.Instantiate (Instantiation (..), instantiateWithArgs)
import Aihc.Tc.Kind (tcTypeKind)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( Expr (..),
    ExprTc (..),
    LiteralSyntax (..),
    Name (..),
    RecordField (..),
    SourceSpan,
    addNameCast,
    addNameTc,
    isConstructorName,
    knownSourceSpan,
    renderName,
  )
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyDeferring)
import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Char (isLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

literalResult :: Expr -> TcM TcType -> TcM (Expr, TcType, WantedConstraints)
literalResult expr typeAction = do
  ty <- typeAction
  pure (setLiteralTc (pendingAnnotation ty [] [] []) expr, ty, mempty)

-- | Infer the type of a variable reference.
inferVar :: Maybe SourceSpan -> Name -> TcM (Expr, TcType, WantedConstraints)
inferVar ambient nameSyntax = do
  (mPending, ty, cts) <- inferNameOccurrence ambient nameSyntax
  -- The name of the variable holds the annotation of the occurrence.
  let annotated = EVar nameSyntax {nameTc = fromTcAnnotation <$> mPending}
      expr =
        case mPending of
          Just _ -> atSpan (knownSourceSpan (nameSourceSpan nameSyntax)) annotated
          Nothing -> annotated
  pure (expr, ty, simpleWanteds cts)

-- | Infer the type of an implicit-parameter use such as @?x@.
--
-- The use has a fresh type and wants @?x@ at that type. The solver connects
-- the wanted constraint to a binding, and the evidence is the bound value.
inferImplicitParam :: Maybe SourceSpan -> Text -> TcM (Expr, TcType, WantedConstraints)
inferImplicitParam sp name = do
  ty <- freshMetaTv
  ct <- newWanted (ImplicitParamOrigin name) sp (IParamPred name ty)
  let expr = atSpan sp (EImplicitParam (Just (fromTcAnnotation (pendingAnnotation ty [] [ctEvVar ct] []))) name)
  pure (expr, ty, simpleWanted ct)

inferOperator :: Maybe SourceSpan -> Name -> TcM (Name, TcType, [Ct])
inferOperator ambient nameSyntax = do
  (mPending, ty, cts) <- inferNameOccurrence ambient nameSyntax
  let name' =
        case mPending of
          Just pending -> annotatePendingName pending nameSyntax
          Nothing -> nameSyntax
  pure (name', ty, cts)

inferNameOccurrence :: Maybe SourceSpan -> Name -> TcM (Maybe TcAnnotation, TcType, [Ct])
inferNameOccurrence ambient nameSyntax = do
  let sp = knownSourceSpan (nameSourceSpan nameSyntax) <|> ambient
      name = renderName nameSyntax
  target <- resolvedTermTarget nameSyntax
  mBinder <- lookupResolvedTerm name target
  -- Only a constructor name can be a pattern synonym.
  when (isConstructorName nameSyntax) $
    rejectUnidirectionalPatSyn sp name target
  case mBinder of
    Just (TcIdBinder scheme _) -> do
      inst <- instantiateWithArgs scheme
      -- A wanted from a nested context keeps the depth of the context.
      -- The application that holds the occurrence decreases the depth by
      -- the number of its value arguments.
      cts <- zipWith (\depth ct -> ct {ctNestedDepth = depth}) (instPredDepths inst) <$> mapM (newWanted (OccurrenceOf name) sp) (instPreds inst)
      let typeArgs = instTypeArgs inst
          inferredCount = length typeArgs - length (instSpecifiedArgs inst)
          evidenceVars = map ctEvVar cts
          pending = occurrenceAnnotation (instType inst) typeArgs inferredCount evidenceVars
      pure (pending, instType inst, cts)
    Just (TcMonoIdBinder ty) -> do
      (instantiatedTy, typeArgs, predicates) <- instantiateSigmaType ty
      cts <- mapM (newWanted (OccurrenceOf name) sp) predicates
      let evidenceVars = map ctEvVar cts
      pure (occurrenceAnnotation instantiatedTy typeArgs 0 evidenceVars, instantiatedTy, cts)
    Nothing -> do
      -- A record field whose type has an existential variable has no
      -- selector function. Record construction, record patterns, and
      -- record wildcards can still name it, but a use as a function is an
      -- error, as in GHC.
      existentialField <- isExistentialRecordField name target
      if existentialField
        then do
          emitError sp (OtherError ("Cannot use record selector " <> T.unpack name <> " as a function due to escaped type variables"))
          ty <- freshMetaTv
          pure (Nothing, ty, [])
        else abortTc ("resolved term missing from type environment: " <> show name <> " resolved as " <> show target)

-- | Whether a term is a record field of a constructor of the same module
-- that has no selector function, because its type has an existential
-- variable.
isExistentialRecordField :: Text -> Entity -> TcM Bool
isExistentialRecordField name target =
  case target of
    EntityGlobal global -> do
      dataTypes <- getModuleDataTypes (globalNameModule global, globalNamePackage global)
      pure $
        or
          [ True
          | dataType <- dataTypes,
            constructor <- dtiConstructors dataType,
            moduleIdentityName (dciOrigin constructor) == globalNameModule global,
            field <- dciFields constructor,
            dcfiLabel field == Just name || dcfiLabel field == Just (globalNameText global)
          ]
    _ -> pure False

-- | A unidirectional pattern synonym has no builder. An expression cannot
-- use it.
rejectUnidirectionalPatSyn :: Maybe SourceSpan -> Text -> Entity -> TcM ()
rejectUnidirectionalPatSyn sp name target = do
  mPatSyn <- lookupPatSynTarget target
  case mPatSyn of
    Just info
      | psiDirection info == PatSynUnidirectionalInfo ->
          emitError sp (OtherError ("unidirectional pattern synonym " <> T.unpack name <> " cannot be used as an expression"))
    _ -> pure ()

occurrenceAnnotation :: TcType -> [TcType] -> Int -> [EvVar] -> Maybe TcAnnotation
occurrenceAnnotation ty typeArgs inferredCount evidenceVars
  | null typeArgs && null evidenceVars = Nothing
  | otherwise = Just (pendingAnnotation ty typeArgs evidenceVars []) {tcAnnInferredTypeArgs = inferredCount}

-- | Infer an overloaded literal that a class method converts.
--
-- @literalResolutions@ holds the resolution of the type of the argument of
-- the method, when the resolver gives it. The argument type of the method
-- must then equal that type. An integer literal is
-- @fromInteger (n :: Integer)@.
--
-- The literal gets one annotation: the result type, with the type
-- arguments and the evidence of the method.
inferOverloadedLiteral :: Maybe SourceSpan -> Text -> [Resolved] -> Resolved -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferOverloadedLiteral ambient methodName literalResolutions resolution literalExpr = do
  let sp = resolutionSpan resolution <|> ambient
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp methodName resolution
  resultTy <- freshMetaTv
  ev <- freshEvVar
  literalArgTy <-
    case methodTy of
      TcFunTy argumentTy _ -> pure argumentTy
      _ -> abortTc (T.unpack methodName <> " does not have a function type")
  literalCts <- concat <$> mapM (\literalResolution -> resolvedLiteralCts sp literalResolution literalArgTy) literalResolutions
  let expectedMethodTy = TcFunTy literalArgTy resultTy
      methodEq =
        mkWantedEqCt
          TypeTrace
            { typeTraceType = methodTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ConstraintTypeOrigin (OccurrenceOf methodName)
            }
          TypeTrace
            { typeTraceType = expectedMethodTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = ConstraintTypeOrigin (LitOrigin sp)
            }
          ev
          (LitOrigin sp)
          sp
      pending =
        pendingAnnotation
          resultTy
          typeArgs
          (map ctEvVar methodCts)
          []
  pure (atSpan sp (setLiteralTc pending literalExpr), resultTy, simpleWanteds (methodCts <> [methodEq] <> literalCts))

inferPrimitiveLiteral :: Resolved -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferPrimitiveLiteral resolution literalExpr = do
  maybeInfo <- lookupResolvedTypeSyntax resolution
  case maybeInfo of
    Just info ->
      literalResult literalExpr (pure (TcTyCon (tciTyCon info) []))
    Nothing ->
      abortTc ("resolved primitive literal type missing from type environment: " <> show (resolutionTarget resolution))

-- | The name of the type of a primitive literal expression.
primitiveLiteralTypeName :: Expr -> Maybe Name
primitiveLiteralTypeName expr =
  case expr of
    EInt _ (LiteralSyntaxPrimitive typeName) _ _ _ -> Just typeName
    EFloat _ (LiteralSyntaxPrimitive typeName) _ _ _ -> Just typeName
    ECharHash _ typeName _ _ -> Just typeName
    EStringHash _ typeName _ _ -> Just typeName
    _ -> Nothing

-- | Give a literal, a quasi-quote, or a Template Haskell quote its
-- annotation. A quote has only a type.
setLiteralTc :: TcAnnotation -> Expr -> Expr
setLiteralTc annotation expr =
  case expr of
    EInt _ syntax value numericType text -> EInt occurrence syntax value numericType text
    EFloat _ syntax value floatType text -> EFloat occurrence syntax value floatType text
    EChar _ value text -> EChar occurrence value text
    ECharHash _ typeName value text -> ECharHash occurrence typeName value text
    EString _ conversion value text -> EString occurrence conversion value text
    EStringHash _ typeName value text -> EStringHash occurrence typeName value text
    EQuasiQuote _ quoter body -> EQuasiQuote quoteType quoter body
    ETHExpQuote _ inner -> ETHExpQuote quoteType inner
    ETHTypedQuote _ inner -> ETHTypedQuote quoteType inner
    ETHDeclQuote _ decls -> ETHDeclQuote quoteType decls
    ETHTypeQuote _ ty -> ETHTypeQuote quoteType ty
    ETHPatQuote _ pat -> ETHPatQuote quoteType pat
    ETHNameQuote _ inner -> ETHNameQuote quoteType inner
    ETHTypeNameQuote _ ty -> ETHTypeNameQuote quoteType ty
    _ -> expr
  where
    quoteType = Just (tcAnnType annotation)
    occurrence = Just (fromTcAnnotation annotation)

-- | Wrap an expression with its instantiation, at a source span.
instantiateExprAt :: Maybe SourceSpan -> TcAnnotation -> Expr -> Expr
instantiateExprAt sp annotation = atSpan sp . ETc (ExprInst (fromTcAnnotation annotation))

annotatePendingName :: TcAnnotation -> Name -> Name
annotatePendingName ann name =
  addNameTc (fromTcAnnotation ann) name

-- | Cast the operator of a section onto the arrow type that the section
-- uses. The operator is equated as @actual ~ arrow@, so the proof runs
-- forwards. A given equality can prove it: with the given @v ~ Diff p@,
-- the operator of @(.-. z)@ has the result type @Diff p@, but the
-- section can have the result type @v@.
annotateOperatorCast :: TcType -> EvVar -> Name -> Name
annotateOperatorCast ty evidence name =
  addNameCast ty evidence name

-- | The application of a constructor that a record construction is. The
-- arguments are the fields in the order of the constructor.
recordConApplication :: Maybe SourceSpan -> Name -> [RecordField Expr] -> Bool -> TcM Expr
recordConApplication sp name fields wildcard = do
  -- The resolver expands a record wildcard into puns, so one that survives
  -- means the constructor's fields were not in scope.
  when wildcard $
    abortTc ("the fields of the record wildcard construction of " <> T.unpack (nameText name) <> " are not in scope at " <> show sp)
  -- A record pattern synonym builds through its builder, which is bound
  -- under the synonym's own name, so both heads expand the same way.
  head' <- lookupRecordHead name
  args <- orderRecordFields sp head' fields missingField
  pure (foldl EApp (EVar name) args)
  where
    -- GHC rejects a construction that leaves out a strict field. A lazy
    -- field that the construction leaves out is bottom. An empty case
    -- expression is bottom of each type. Its scrutinee is the character
    -- @\\0@ with the name of the field as its source text, and the
    -- desugarer makes it a call of @recConError@, as in GHC. The span of the
    -- construction gives the location of the error.
    missingField label strict
      | strict =
          abortTc ("record construction of " <> T.unpack (nameText name) <> " does not give the strict field " <> show (fromMaybe "<positional>" label) <> " at " <> show sp)
      | otherwise =
          pure (maybe id ESourceSpan sp (ECase Nothing (EChar Nothing '\0' (fromMaybe "<positional>" label)) []))

-- | Whether a record label is a variable identifier, and not an operator.
isVariableLabel :: Text -> Bool
isVariableLabel label =
  case T.uncons label of
    Just (first, _) -> isLower first || first == '_'
    Nothing -> False

-- | A record dot projection such as @(.x.y)@ is a function. It applies
-- getField at each label in turn, first @x@ and then @y@. The checked
-- argument type of the annotation is the record type.
inferGetFieldProjection :: Maybe SourceSpan -> Name -> Resolved -> [Name] -> TcM (Expr, TcType, WantedConstraints)
inferGetFieldProjection sp method resolution fields = do
  argumentTy <- freshMetaTv
  (fields', resultTy, cts) <- selectFields argumentTy fields
  let projectionTy = TcFunTy argumentTy resultTy
      pending = pendingAnnotation projectionTy [] [] [argumentTy]
  pure
    ( atSpan sp (EGetFieldProjection (Just (fromTcAnnotation pending)) method fields'),
      projectionTy,
      simpleWanteds cts
    )
  where
    selectFields recordTy [] = pure ([], recordTy, [])
    selectFields recordTy (field : rest) = do
      (field', fieldTy, fieldCts) <- inferFieldSelection sp resolution recordTy field
      (rest', resultTy, restCts) <- selectFields fieldTy rest
      pure (field' : rest', resultTy, fieldCts <> restCts)

-- | Apply getField at the label of one field to a value of the record type.
--
-- The first specified type argument of getField is the label, as in
-- @getField \@"x"@. The label is a type-level symbol. The field name gets
-- the occurrence annotation of getField, with its type arguments and its
-- evidence. The field name also gets the cast onto the type that the
-- selection uses: a given equality can be what makes getField fit the
-- record. The result is the type of the field.
inferFieldSelection :: Maybe SourceSpan -> Resolved -> TcType -> Name -> TcM (Name, TcType, [Ct])
inferFieldSelection ambient resolution recordTy field = do
  let sp = knownSourceSpan (nameSourceSpan field) <|> ambient
  instantiated <- instantiateAtLabel sp "getField" resolution (nameText field)
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- useSyntaxMethodAt sp "getField" (TcFunTy recordTy resultTy) instantiated
  pure (annotateMethod field, resultTy, methodCts)

-- | An overloaded label applies the fromLabel syntax term at the label, as
-- GHC does. The expression @#x@ is @fromLabel \@"x"@. The type of fromLabel
-- is @IsLabel x a => a@, thus the label has the type @a@.
--
-- The method name gets the method annotation, and the expression gets the
-- result annotation.
inferOverloadedLabel :: Maybe SourceSpan -> Name -> Resolved -> Text -> Text -> TcM (Expr, TcType, WantedConstraints)
inferOverloadedLabel sp method resolution label text = do
  (methodTy, typeArgs, methodCts) <- instantiateAtLabel sp "fromLabel" resolution label
  let pending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure
    ( atSpan sp (EOverloadedLabel (Just methodTy) (annotatePendingName pending method) label text),
      methodTy,
      simpleWanteds methodCts
    )

-- | Instantiate a resolved method at a label. The first specified type
-- argument of the method is the label, as in @getField \@"x"@ or
-- @fromLabel \@"x"@. The label is a type-level symbol. The result has the
-- type of the method, its type arguments, and its constraints.
instantiateAtLabel :: Maybe SourceSpan -> Text -> Resolved -> Text -> TcM (TcType, [TcType], [Ct])
instantiateAtLabel sp methodName resolution labelText = do
  let label = TcTyLit (TyLitSymbol labelText)
  mBinder <- lookupResolvedTerm methodName (resolutionTarget resolution)
  (methodTy, typeArgs, specifiedArgs, predicates) <-
    case mBinder of
      Just (TcIdBinder scheme _) -> do
        inst <- instantiateWithArgs scheme
        pure (instType inst, instTypeArgs inst, instSpecifiedArgs inst, instPreds inst)
      Just (TcMonoIdBinder ty) -> pure (ty, [], [], [])
      Nothing -> abortTc ("resolved " <> T.unpack methodName <> " is missing from the type environment: " <> show (resolutionTarget resolution))
  methodCts <- mapM (newWanted (OccurrenceOf methodName) sp) predicates
  labelCts <-
    case specifiedArgs of
      labelArg : _ -> do
        labelKind <- tcTypeKind labelArg
        symbolKind <- tcTypeKind label
        kindDeferred <- unifyDeferring sp (OccurrenceOf methodName) labelKind symbolKind
        labelDeferred <- unifyDeferring sp (OccurrenceOf methodName) labelArg label
        mapM deferredEquality (kindDeferred <> labelDeferred)
      [] -> do
        emitError sp (OtherError (T.unpack methodName <> " has no type argument for a label"))
        pure []
  pure (methodTy, typeArgs, methodCts <> labelCts)
  where
    deferredEquality (left, right) =
      newWanted (OccurrenceOf methodName) sp (EqPred left right)

-- | Check a resolved syntax method, such as @>>=@ or ifThenElse, against
-- the type that the syntax uses it at. The result is the annotation of the
-- method name and the constraints.
checkSyntaxMethod :: Maybe SourceSpan -> Text -> Resolved -> TcType -> TcM (Name -> Name, [Ct])
checkSyntaxMethod sp methodName resolution expectedTy =
  inferResolvedSyntaxMethod sp methodName resolution >>= useSyntaxMethodAt sp methodName expectedTy

-- | Use an instantiated syntax method at the type that the syntax gives.
--
-- The method name gets its checked type, and the cast onto the type that
-- the syntax uses it at. The cast goes first. The method is equated as
-- @method ~ (action -> continuation -> block)@, so the proof runs forwards.
-- A given equality can be what makes the method fit the syntax.
useSyntaxMethodAt :: Maybe SourceSpan -> Text -> TcType -> (TcType, [TcType], [Ct]) -> TcM (Name -> Name, [Ct])
useSyntaxMethodAt sp methodName expectedTy (methodTy, typeArgs, methodCts) = do
  equality <- newWanted (OccurrenceOf methodName) sp (EqPred methodTy expectedTy)
  let pending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure (addNameTc (fromTcAnnotation pending) . addNameCast expectedTy (ctEvVar equality), methodCts <> [equality])

-- | Instantiate a resolved syntax method such as enumFrom or ifThenElse.
inferResolvedSyntaxMethod :: Maybe SourceSpan -> Text -> Resolved -> TcM (TcType, [TcType], [Ct])
inferResolvedSyntaxMethod sp methodName resolution = do
  mBinder <- lookupResolvedTerm methodName (resolutionTarget resolution)
  case mBinder of
    Just (TcIdBinder scheme _) -> do
      inst <- instantiateWithArgs scheme
      cts <- mapM (newWanted (OccurrenceOf methodName) sp) (instPreds inst)
      pure (instType inst, instTypeArgs inst, cts)
    Just (TcMonoIdBinder ty) -> pure (ty, [], [])
    Nothing ->
      abortTc ("resolved " <> T.unpack methodName <> " is missing from the type environment: " <> show (resolutionTarget resolution))

-- | The identity and an instantiation of one wired list constructor.
instantiateListConstructor :: Maybe SourceSpan -> (TcWiring -> TyCon) -> TcM (TyCon, Instantiation)
instantiateListConstructor sp select = do
  wired <- wiredTyConIdentity select
  maybeBinder <- lookupWiredTerm wired
  let name = tyConName wired
  case maybeBinder of
    Just (TcIdBinder scheme _) -> (,) wired <$> instantiateWithArgs scheme
    Just TcMonoIdBinder {} ->
      abortTc ("the wired list constructor is monomorphic at " <> show sp <> ": " <> show name)
    Nothing ->
      abortTc ("the wired list constructor is missing at " <> show sp <> ": " <> show name)

resolvedListTyCon :: TcM TyCon
resolvedListTyCon = listTyConOfWiring

-- | The constraint that equates the argument of a literal method with the
-- resolved type of the literal.
--
-- The list is empty when the built-in scope does not give that type.
resolvedLiteralCts :: Maybe SourceSpan -> Resolved -> TcType -> TcM [Ct]
resolvedLiteralCts sp literalResolution argumentTy = do
  maybeInfo <- lookupResolvedTypeSyntax literalResolution
  case maybeInfo of
    Nothing -> pure []
    Just info -> pure <$> newWanted (LitOrigin sp) sp (EqPred argumentTy (TcTyCon (tciTyCon info) []))
