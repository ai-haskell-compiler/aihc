{-# LANGUAGE OverloadedStrings #-}

-- | Constraint generation for expressions.
--
-- This module implements bidirectional type inference/checking for the
-- surface expression language. It walks the surface AST and returns the same
-- expression with pending type-checker annotations attached at the exact sites
-- that produced them.
module Aihc.Tc.Generate.Expr
  ( inferExpr,
    inferExprAt,
    checkExpr,
    checkRhs,
  )
where

import Aihc.Resolve (RecKnotVariables (..), Resolved (..), displayIdentifier, resolvedOf)
import Aihc.Tc.Annotations (TcAbstraction (..), TcAnnotated (..), TcAnnotation (..), TcOccurrence (..), TcRecStmt (..), TcWrapped (..), TcWrapper (..), abstractionWrapper, composeWrappers, instantiationWrapper, pendingAnnotation, pendingCast, CastDirection (..), pendingTypeLambdaAnnotation)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..), PatSynDirection (..), PatSynInfo (..), RecordHead (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (EvTerm (..), EvVar)
import Aihc.Tc.Generate.Bind (checkGuardedRhss, checkLocalDecls, freeVarsCompStmts, freeVarsExpr, inferGuardQualifiers, inferGuardedRhss, inferLocalDecls, localSigToScheme, prepareScrutinee)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Generate.PatternBranch (solvePatternBranch)
import Aihc.Tc.Generate.Record (lookupRecordHead, orderRecordFields, recordFieldLabel, recordHeadNameSyntax, recordUpdateHeads, synthesizedRecordLocal)
import Aihc.Tc.Instantiate (Instantiation (..), instantiateWithArgs)
import Aihc.Tc.Kind (checkSurfaceType, explicitForallNames, scopedSigTyVars, tcTypeKind, unboxedSumType)
import Aihc.Tc.Monad
import Aihc.Tc.QuickLook (quickLookUnify)
import Aihc.Tc.Solve (SolveResult (..), solveTree, typeTyVars, unifyWithoutGivens)
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), reduceByInstance, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reduceTypeFamilies)
import Aihc.Tc.Solve.FunDep (improveFunDeps)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax
  ( noSourceSpan, SourceSpan, mkUnqualifiedName, nameResolved,
    ArithSeq (..),
    ArrowKind (..),
    TyVarBinder (..),
    CaseAlt (..),
    Cmd (..),
    CompStmt (..),
    Decl (..),
    DoBindMethods (..),
    DoFlavor (..),
    DoRecMethods (..),
    DoStmt (..),
    Expr (..),
    ExprTc (..),
    FloatType (..),
    GuardedRhs (..),
    LambdaCaseAlt (..),
    LiteralSyntax (..),
    Name (..),
    NameType (..),
    NumericType (..),
    Pattern (..),
    PatternTc (..),
    Pragma,
    ProcChoice (..),
    ProcMethods (..),
    RecordField (..),
    Rhs (..),
    SourceSpan,
    TcCmd (..),
    TcCmdTop (..),
    TcProc (..),
    TupleFlavor (..),
    Type (..),
    TypeLiteral (..),
    TypePromotion (..),
    UnqualifiedName (..),
    addNameCast,
    addNameTc,
    annotateBranchCast,
    annotateGeneratorCast,
    annotateTransformCast,
    annotateExprCast,
    annotateFunCast,
    annotateRhsCast,
    annotateSigCast,
    knownSourceSpan,
    arithSeqMethod,
    mapArithSeqMethod,
    peelExprSourceSpan,
    qualifyName,
    setCompStmtTc,
  )
import Aihc.Tc.Syntax.Traverse (Walk (..), Walkable, collected, idWalk, runCollect, walk)
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyDeferring, unifyDeferringUnderGivens, unifyTypes)
import Aihc.Tc.Zonk (zonkImplicitParamPred, zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, mfilter, when, zipWithM)
import Data.Bifunctor qualified as Bifunctor
import Data.Char (isLower, isUpper)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (nubBy, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Infer the type of an expression.
--
-- Returns the pending-annotated expression, the inferred type, and wanted
-- constraints.
inferExpr :: Expr -> TcM (Expr, TcType, WantedConstraints)
inferExpr = inferExprAt Nothing

inferExprAt :: Maybe SourceSpan -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferExprAt ambient expr = case expr of
  EInt _ (LiteralSyntaxOverloaded integerType conversion) _ TInteger _
    | Just resolution <- syntaxResolution conversion ->
        inferOverloadedLiteral ambient "fromInteger" (maybeToList (integerType >>= syntaxResolution)) resolution expr
  EFloat _ (LiteralSyntaxOverloaded _ conversion) _ TFractional _
    | Just resolution <- syntaxResolution conversion ->
        inferOverloadedLiteral ambient "fromRational" [] resolution expr
  EString _ (Just conversion) _ _
    | Just resolution <- syntaxResolution conversion ->
        inferOverloadedLiteral ambient "fromString" [] resolution expr
  EList _ syntax (Just method) items
    | Just resolution <- syntaxResolution method ->
        inferOverloadedList (resolutionSpan resolution <|> ambient) syntax method resolution items
  EArithSeq _ (Just method) arithSeq
    | Just resolution <- syntaxResolution method ->
        inferOverloadedSequence (resolutionSpan resolution <|> ambient) method resolution arithSeq
  _
    | Just typeName <- primitiveLiteralTypeName expr,
      Just resolution <- syntaxResolution typeName ->
        inferPrimitiveLiteral resolution expr
  EIf _ (Just method) cond thenE elseE
    | Just resolution <- syntaxResolution method ->
        inferRebindableIf (resolutionSpan resolution <|> ambient) method resolution cond thenE elseE
  ENegate _ method inner
    | Just resolution <- syntaxResolution method ->
        inferNegate (resolutionSpan resolution <|> ambient) method resolution inner
  EStatic _ method inner
    | Just resolution <- syntaxResolution method ->
        inferStatic (resolutionSpan resolution <|> ambient) method resolution inner
  EOverloadedLabel _ method label text
    | Just resolution <- syntaxResolution method ->
        inferOverloadedLabel (resolutionSpan resolution <|> ambient) method resolution label text
  EGetField _ method record field
    | Just resolution <- syntaxResolution method ->
        inferGetField (resolutionSpan resolution <|> ambient) method resolution record field
  EGetFieldProjection _ method fields
    | Just resolution <- syntaxResolution method ->
        inferGetFieldProjection (resolutionSpan resolution <|> ambient) method resolution fields
  EVar name ->
    inferVar (exprSpan expr <|> ambient) name
  EImplicitParam _ name ->
    inferImplicitParam (exprSpan expr <|> ambient) name
  EInt {} ->
    abortTc "integer literal is missing its resolver type annotation"
  EFloat {} ->
    abortTc "fractional literal is missing its resolver type annotation"
  EChar _ _ _ ->
    literalResult expr charType
  ECharHash {} ->
    abortTc "primitive character literal is missing its resolver type annotation"
  EString {} ->
    literalResult expr stringType
  EStringHash {} ->
    abortTc "primitive string literal is missing its resolver type annotation"
  ELambdaPats _ pats body ->
    inferLambda (exprSpan expr <|> ambient) pats body
  ELambdaCase _ alts ->
    inferLambdaCase (exprSpan expr <|> ambient) alts
  ELambdaCases _ alts ->
    inferLambdaCases (exprSpan expr <|> ambient) alts
  EApp {} ->
    inferApplicationSpine ambient expr
  ETypeApp {} ->
    inferApplicationSpine ambient expr
  EInfix {} ->
    inferApplicationSpine ambient expr
  ESectionL _ inner op ->
    inferSectionL (exprSpan expr <|> ambient) inner op
  ESectionR _ op inner ->
    inferSectionR (exprSpan expr <|> ambient) op inner
  EIf _ method cond thenE elseE ->
    inferIf (exprSpan expr <|> ambient) method cond thenE elseE
  EMultiWayIf _ alternatives ->
    inferMultiWayIf (exprSpan expr <|> ambient) alternatives
  ECase _ scrutinee alts ->
    inferCase (exprSpan expr <|> ambient) scrutinee alts
  ERecordCon name fields wildcard ->
    inferRecordCon (knownSourceSpan (nameSourceSpan name) <|> ambient) name fields wildcard
  ERecordUpd record fields ->
    inferRecordUpdate (exprSpan expr <|> ambient) record fields
  ELetDecls decls body -> do
    (decls', body', bodyTy, cts) <- inferLocalDecls inferExpr decls (inferExpr body)
    pure (ELetDecls decls' body', bodyTy, cts)
  EParen inner -> do
    (inner', ty, cts) <- inferExprAt (exprSpan expr <|> ambient) inner
    pure (EParen inner', ty, cts)
  -- An expression pragma such as SCC does not change the type. The
  -- compiler ignores pragmas and keeps the wrapped expression.
  EPragma pragma inner -> do
    (inner', ty, cts) <- inferExprAt ambient inner
    pure (EPragma pragma inner', ty, cts)
  ETypeSig inner tyAnn -> do
    inferTypeSig (exprSpan expr <|> ambient) inner tyAnn
  ENegate _ method inner -> do
    (inner', innerTy, cs) <- inferExpr inner
    pure (ENegate Nothing method inner', innerTy, cs)
  EStatic _ method inner -> do
    (inner', innerTy, cs) <- inferExpr inner
    pure (EStatic Nothing method inner', innerTy, cs)
  ESourceSpan ann inner -> do
    (inner', ty, cts) <- inferExprAt (knownSourceSpan ann <|> ambient) inner
    pure (ESourceSpan ann inner', ty, cts)
  ETc ann inner -> do
    (inner', ty, cts) <- inferExprAt ambient inner
    pure (ETc ann inner', ty, cts)
  ETuple _ syntax flavor elems ->
    inferTuple (exprSpan expr <|> ambient) syntax flavor elems
  EUnboxedSum _ alternative arity inner -> do
    (inner', innerType, constraints) <- inferExprAt ambient inner
    types <- mapM (\index -> if index == alternative then pure innerType else freshMetaTv) [0 .. arity - 1]
    sumType <- unboxedSumType types
    let pending = pendingAnnotation sumType types [] []
    pure (atSpan ambient (EUnboxedSum (Just (fromTcAnnotation pending)) alternative arity inner'), sumType, constraints)
  EList _ syntax _ elems ->
    inferList (exprSpan expr <|> ambient) syntax elems
  EListComp _ body quals ->
    inferListComp (exprSpan expr <|> ambient) body quals
  EListCompParallel _ body branches ->
    inferListCompParallel (exprSpan expr <|> ambient) body branches
  EArithSeq _ _ arithSeq ->
    inferArithSeq (exprSpan expr <|> ambient) arithSeq
  EDo _ stmts flavor ->
    inferDo (exprSpan expr <|> ambient) flavor stmts
  EProc _ methods pat command ->
    inferProc (exprSpan expr <|> ambient) methods pat command
  -- A Template Haskell quote or a quasi-quote compiles to a runtime
  -- error, so it has any type the context wants. The splices in an
  -- untyped quote must use the monad of the quote.
  _ | isTemplateHaskellQuote expr -> inferTemplateHaskellQuote (exprSpan expr <|> ambient) expr
  EQuasiQuote {} -> literalResult expr freshMetaTv
  other -> do
    emitError (exprSpan expr <|> ambient) (OtherError ("unsupported expression form in TC MVP: " ++ take 50 (show other)))
    ty <- freshMetaTv
    pure (expr, ty, mempty)

-- | A Template Haskell quote such as @[| e |]@, @[t| ty |]@, or @'name@.
isTemplateHaskellQuote :: Expr -> Bool
isTemplateHaskellQuote expr =
  case expr of
    ETHExpQuote {} -> True
    ETHTypedQuote {} -> True
    ETHDeclQuote {} -> True
    ETHTypeQuote {} -> True
    ETHPatQuote {} -> True
    ETHNameQuote {} -> True
    ETHTypeNameQuote {} -> True
    _ -> False

-- | Infer the type of a Template Haskell quote.
--
-- The type checker does not check the body of a quote. But each splice in
-- the body of an untyped quote is an expression at the level of the quote.
-- GHC gives the quote the type @m t@ and gives each splice a type @m s@ with
-- the same @m@. Thus a splice can fix the monad of a local binding that only
-- the splice uses.
inferTemplateHaskellQuote :: Maybe SourceSpan -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferTemplateHaskellQuote sp expr =
  case untypedQuoteSplices expr of
    [] -> literalResult expr freshMetaTv
    splices -> do
      monad <- freshMetaTv
      quoteTy <- TcAppTy monad <$> freshMetaTv
      spliceCts <- mconcat <$> mapM (spliceConstraints monad) splices
      pure (setLiteralTc (pendingAnnotation quoteTy [] [] []) expr, quoteTy, spliceCts)
  where
    spliceConstraints monad splice = do
      (_, spliceTy, cts) <- inferExprAt sp splice
      resultTy <- freshMetaTv
      ev <- freshEvVar
      pure (simpleWanted (mkWantedCt (EqPred spliceTy (TcAppTy monad resultTy)) ev (AppOrigin sp) sp) <> cts)

-- | The splice expressions in the body of an untyped quote.
--
-- The search does not go into a nested quote, because the splices of a
-- nested quote are at a different level.
untypedQuoteSplices :: Expr -> [Expr]
untypedQuoteSplices expr =
  case peelExprSourceSpan expr of
    ETHExpQuote _ body -> quoteBodySplices body
    ETHDeclQuote _ decls -> concatMap quoteBodySplices decls
    ETHTypeQuote _ ty -> quoteBodySplices ty
    ETHPatQuote _ pat -> quoteBodySplices pat
    _ -> []

quoteBodySplices :: (Walkable a) => a -> [Expr]
quoteBodySplices =
  runCollect
    ( walk
        idWalk
          { walkPlainNames = False,
            walkExpr = \children expr ->
              case expr of
                ETHSplice inner -> collected [inner]
                _
                  | isTemplateHaskellQuote expr -> collected []
                  | otherwise -> children expr,
            walkType = \children ty ->
              case ty of
                TSplice inner -> collected [inner]
                _ -> children ty,
            walkPattern = \children pat ->
              case pat of
                PSplice inner -> collected [inner]
                _ -> children pat,
            walkDecl = \children decl ->
              case decl of
                DeclSplice inner -> collected [inner]
                _ -> children decl
          }
    )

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
  ev <- freshEvVar
  let ct = mkWantedCt (IParamPred name ty) ev (ImplicitParamOrigin name) sp
      expr = atSpan sp (EImplicitParam (Just (fromTcAnnotation (pendingAnnotation ty [] [ev] []))) name)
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
      name = nameToText nameSyntax
  target <- resolvedTermTarget nameSyntax
  mBinder <- lookupResolvedTerm name target
  rejectUnidirectionalPatSyn sp name target
  case mBinder of
    Just (TcIdBinder scheme _) -> do
      inst <- instantiateWithArgs scheme
      -- A wanted from a nested context keeps the depth of the context.
      -- The application that holds the occurrence decreases the depth by
      -- the number of its value arguments.
      cts <- zipWith (\depth ct -> ct {ctNestedDepth = depth}) (instPredDepths inst) <$> mapM (predToCt sp name) (instPreds inst)
      let typeArgs = instTypeArgs inst
          inferredCount = length typeArgs - length (instSpecifiedArgs inst)
          evidenceVars = map ctEvVar cts
          pending = occurrenceAnnotation (instType inst) typeArgs inferredCount evidenceVars
      pure (pending, instType inst, cts)
    Just (TcMonoIdBinder ty) -> do
      (instantiatedTy, typeArgs, predicates) <- instantiateSigmaType ty
      cts <- mapM (predToCt sp name) predicates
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
            snd (dciOrigin constructor) == globalNameModule global,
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

-- | Quantify free variables in an expression signature. Each name denotes
-- one variable. Keep variables from the enclosing scope unchanged.
-- 'sigToScheme' also permits a result of any @TYPE r@ kind.
--
-- An expression signature is complete, as a local signature is. Thus
-- 'localSigToScheme' settles its kind meta-variables. In @(m :: ST s
-- ())@, the kind of @s@ is a meta-variable that the check of the
-- signature solves to 'Type'. Without the zonk, the instantiation of @s@
-- gets the unzonked kind, and the family instance @PrimState (ST s)@
-- does not match it.
inferTypeSig :: Maybe SourceSpan -> Expr -> Type -> TcM (Expr, TcType, WantedConstraints)
inferTypeSig sp inner tyAnn = do
  sigTy <- schemeToType <$> localSigToScheme tyAnn
  if isPolyType sigTy
    then inferPolyTypeSig sp inner tyAnn sigTy
    else inferMonoTypeSig sp inner tyAnn sigTy

-- | An expression signature that is a polytype cannot be equated with the
-- inferred type of the expression: the expression is checked against the
-- skolemized signature, with its context as givens and its explicit
-- @forall@ variables in scope, exactly as a higher-rank argument is. The
-- signature is then instantiated again, because the expression itself
-- stands where a monotype is expected.
inferPolyTypeSig :: Maybe SourceSpan -> Expr -> Type -> TcType -> TcM (Expr, TcType, WantedConstraints)
inferPolyTypeSig sp inner tyAnn sigTy = do
  boundary <- getUniqueBoundary
  skolemized@(skolems, _, sigBody) <- pushTcLevel (skolemizeSigmaType sigTy)
  let scope = scopedSigTyVars (explicitForallNames tyAnn) skolems
  (inner', innerTy, innerCts) <-
    withScopedTyVars scope $
      if checksExpectedResult inner
        then checkExpr sigBody inner
        else inferExprAt sp inner
  (annotatedInner, residualCts) <-
    finishHigherRankArgument sp boundary sigTy skolemized inner' innerTy innerCts
  (instantiatedTy, typeArgs, predicates) <- instantiateSigmaType sigTy
  instantiationCts <- mapM (predToCt sp "<expression>") predicates
  let pending = pendingAnnotation instantiatedTy typeArgs (map ctEvVar instantiationCts) []
  pure
    ( instantiateExprAt sp pending (ETypeSig annotatedInner tyAnn),
      instantiatedTy,
      residualCts <> simpleWanteds instantiationCts
    )

inferMonoTypeSig :: Maybe SourceSpan -> Expr -> Type -> TcType -> TcM (Expr, TcType, WantedConstraints)
inferMonoTypeSig sp inner tyAnn sigTy = do
  (inner', innerTy, cts) <- inferExprAt sp inner
  ev <- freshEvVar
  let sigCt =
        mkWantedEqCt
          TypeTrace
            { typeTraceType = innerTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ExpressionTypeOrigin sp
            }
          TypeTrace
            { typeTraceType = sigTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = TypeSignatureOrigin "<expression>" sp
            }
          ev
          (SigOrigin sp)
          sp
  -- A given equality can be what proves the signature, and then FC needs
  -- the cast the proof carries. The annotation is dropped again when the
  -- proof is reflexivity.
  pure (annotateSigCast sigTy ev (ETypeSig inner' tyAnn), sigTy, cts <> simpleWanted sigCt)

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

-- | The resolution of a syntax name, when the resolver found it.
syntaxResolution :: Name -> Maybe Resolved
syntaxResolution name = nameResolution name >>= resolvedOf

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

-- | Give an expression its source span, if it has one.
atSpan :: Maybe SourceSpan -> Expr -> Expr
atSpan Nothing = id
atSpan (Just sp) = ESourceSpan sp

-- | Wrap an expression with its instantiation, at a source span.
instantiateExprAt :: Maybe SourceSpan -> TcAnnotation -> Expr -> Expr
instantiateExprAt sp annotation = atSpan sp . ETc (ExprInst (fromTcAnnotation annotation))

annotatePendingName :: TcAnnotation -> Name -> Name
annotatePendingName ann name =
  addNameTc (fromTcAnnotation ann) name

-- | Give the name of a syntax method its checked type, and the cast onto
-- the type that the syntax uses it at. The cast goes first. Examples are
-- the method of a do statement and the fromListN method of an overloaded
-- list. The method is equated as @method ~ (action -> continuation ->
-- block)@, so the proof runs forwards. A given equality can be what makes
-- the method fit the syntax.
annotateSyntaxMethodName :: TcType -> EvVar -> TcAnnotation -> Name -> Name
annotateSyntaxMethodName ty evidence pending name =
  addNameTc (fromTcAnnotation pending) (addNameCast ty evidence name)

-- | Cast the operator of a section onto the arrow type that the section
-- uses. The operator is equated as @actual ~ arrow@, so the proof runs
-- forwards. A given equality can prove it: with the given @v ~ Diff p@,
-- the operator of @(.-. z)@ has the result type @Diff p@, but the
-- section can have the result type @v@.
annotateOperatorCast :: TcType -> EvVar -> Name -> Name
annotateOperatorCast ty evidence name =
  addNameCast ty evidence name

-- | Convert a predicate to a wanted constraint.
predToCt :: Maybe SourceSpan -> Text -> Pred -> TcM Ct
predToCt sp name p = do
  ev <- freshEvVar
  pure $
    mkWantedCt p ev (OccurrenceOf name) sp

-- | Infer the type of a lambda expression.
inferLambda :: Maybe SourceSpan -> [Pattern] -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferLambda sp pats body = do
  argTys <- mapM (const freshMetaTv) pats
  pushTcLevel $ do
    patCheck <- checkFunctionPatterns sp (zip pats argTys)
    (body', bodyTy, bodyCts) <- withPatternScope patCheck (inferExpr body)
    remainingCts <- solvePatternBranch sp patCheck bodyCts
    let funTy = foldr TcFunTy bodyTy argTys
        pats' = zipWith (annotateLambdaPattern (pcBindings patCheck)) argTys (pcPatterns patCheck)
        lambda = atSpan sp (ELambdaPats (Just funTy) pats' body')
    pure (lambda, funTy, remainingCts)

annotateLambdaPattern :: [(UnqualifiedName, TcType)] -> TcType -> Pattern -> Pattern
annotateLambdaPattern bindings argTy pat =
  let annotated = annotatePatternBindings bindings pat
   in if lambdaPatternCarriesBinderType annotated
        then annotated
        else PTc (PatternType (fromTcAnnotation (pendingAnnotation argTy [] [] []))) annotated

lambdaPatternCarriesBinderType :: Pattern -> Bool
lambdaPatternCarriesBinderType (PSourceSpan _ inner) = lambdaPatternCarriesBinderType inner
lambdaPatternCarriesBinderType (PTc _ inner) = lambdaPatternCarriesBinderType inner
lambdaPatternCarriesBinderType PVar {} = True
lambdaPatternCarriesBinderType (PParen inner) = lambdaPatternCarriesBinderType inner
lambdaPatternCarriesBinderType PAs {} = True
lambdaPatternCarriesBinderType (PStrict inner) = lambdaPatternCarriesBinderType inner
lambdaPatternCarriesBinderType (PIrrefutable inner) = lambdaPatternCarriesBinderType inner
lambdaPatternCarriesBinderType (PTypeSig inner _) = lambdaPatternCarriesBinderType inner
lambdaPatternCarriesBinderType _ = False

inferLambdaCase :: Maybe SourceSpan -> [CaseAlt Expr] -> TcM (Expr, TcType, WantedConstraints)
inferLambdaCase sp alts = do
  argTy <- freshMetaTv
  resTy <- freshMetaTv
  lambdaCaseWith sp argTy resTy alts

-- | Check a lambda-case with known argument and result types. The
-- alternatives then see the skolems of the expected type, and a GADT
-- pattern can refine them with its givens.
lambdaCaseWith :: Maybe SourceSpan -> TcType -> TcType -> [CaseAlt Expr] -> TcM (Expr, TcType, WantedConstraints)
lambdaCaseWith sp argTy resTy alts = do
  (alts', cts) <- inferCaseAlts sp argTy resTy alts
  -- The desugarer reads the type of the function from this annotation. A
  -- lambda-case with no alternative has no other source of it.
  let funTy = TcFunTy argTy resTy
  pure (atSpan sp (ELambdaCase (Just funTy) alts'), funTy, cts)

-- | Pass the expected result into case branches before equality refinement.
checkExpr :: TcType -> Expr -> TcM (Expr, TcType, WantedConstraints)
checkExpr expected expression = case expression of
  ESourceSpan annotation inner | Just check <- spannedCheck (knownSourceSpan annotation) inner -> do
    (inner', ty, constraints) <- check
    pure (ESourceSpan annotation inner', ty, constraints)
  ESourceSpan annotation inner | checksExpectedResult inner -> do
    (inner', ty, constraints) <- checkExpr expected inner
    pure (ESourceSpan annotation inner', ty, constraints)
  ETc annotation inner | checksExpectedResult inner -> do
    (inner', ty, constraints) <- checkExpr expected inner
    pure (ETc annotation inner', ty, constraints)
  EParen inner -> do
    (inner', ty, constraints) <- checkExpr expected inner
    pure (EParen inner', ty, constraints)
  -- A pragma does not change the type, so the expected type goes through it.
  EPragma pragma inner -> do
    (inner', ty, constraints) <- checkExpr expected inner
    pure (EPragma pragma inner', ty, constraints)
  ELambdaPats _ patterns body -> checkLambda expected (exprSpan expression) patterns body
  ELambdaCase _ alternatives -> do
    expectedParts <- splitExpectedFunction 1 expected
    case expectedParts of
      Just ([argumentType], resultType) -> lambdaCaseWith (exprSpan expression) argumentType resultType alternatives
      _ -> inferExpr expression
  ELambdaCases _ alternatives -> do
    expectedParts <- splitExpectedFunction (lambdaCasesArity alternatives) expected
    case expectedParts of
      Just (argumentTypes, resultType) -> lambdaCasesWith (exprSpan expression) argumentTypes resultType alternatives
      Nothing -> inferExpr expression
  EList _ syntax Nothing elements -> inferListWithExpected (Just expected) (exprSpan expression) syntax elements
  ECase _ scrutinee alternatives -> do
    (scrutinee', scrutineeType, constraints) <- inferExpr scrutinee
    prepareScrutinee (wcSimple constraints)
    (alternatives', branchConstraints) <- inferCaseAlts (exprSpan expression) scrutineeType expected alternatives
    pure (atSpan (exprSpan expression) (ECase (Just expected) scrutinee' alternatives'), expected, constraints <> branchConstraints)
  EDo _ statements flavor | isMonadicDoFlavor flavor -> do
    (statements', ty, constraints) <- inferDoStmtsWith (Just expected) (exprSpan expression) statements
    pure (atSpan (exprSpan expression) (EDo (Just ty) statements' flavor), ty, constraints)
  ELetDecls declarations body -> do
    (declarations', body', ty, constraints) <- checkLocalDecls inferExpr expected declarations (checkExpr expected body)
    pure (ELetDecls declarations' body', ty, constraints)
  -- Each alternative of a multi-way if gets the expected type, as each
  -- alternative of a case does. A GADT match in an alternative then does
  -- not fix the result type at a type with its existentials.
  EMultiWayIf _ alternatives -> do
    (alternatives', ty, constraints) <- checkGuardedRhss inferExpr (checkExpr expected) expected alternatives
    pure (atSpan (exprSpan expression) (EMultiWayIf (Just ty) alternatives'), ty, constraints)
  _
    | Just check <- spannedCheck (exprSpan expression) expression -> check
    | isAnnotatedApplication expression -> checkApplicationAt Nothing expression >>= subsumeToExpected (exprSpan expression) expected
    | isBareVariable expression -> inferExpr expression >>= quickLookBareVariable >>= subsumeToExpected (exprSpan expression) expected
    | otherwise -> inferExpr expression >>= subsumeToExpected (exprSpan expression) expected
  where
    -- A variable without arguments is an application with no arguments,
    -- as in GHC. Where the expected type has a polytype in it, the quick
    -- look of the result type can bind an instantiation variable to that
    -- polytype. In @axes = V0@ with the expected type @V0 (forall f.
    -- Functor f => (a -> f a) -> V0 a -> f (V0 a))@, it binds the
    -- parameter of @V0@. The equality cannot give a polytype to a
    -- variable. Other expected types get no look, and the equality
    -- relates the types as before.
    quickLookBareVariable result@(expr, actualTy, _) = do
      expectedBody <- qualifiedBody <$> zonkType expected
      when (not (isPolyType expectedBody) && mentionsPolyType expectedBody) $ do
        let variables = IntSet.fromList (map uniqueKey (concatMap typeMetaVariables (instantiatedTypeArgs expr)))
        quickLookUnify variables expectedBody actualTy
      pure result
    -- The checks that need the source span of the expression. A record
    -- update and a list comprehension use it as 'inferExprAt' does. The
    -- expected type can select the data type of a record update, as in GHC
    -- (see 'inferRecordUpdateWith'). The element type of an expected list
    -- type goes to the body of a list comprehension. In @tx {outputs = [o
    -- {value = o.value - 1} | o <- tx.outputs]}@ of haskoin-core, it
    -- selects the data type of the inner record update.
    spannedCheck sp expr = case expr of
      ERecordUpd record fields ->
        Just (inferRecordUpdateWith (Just expected) sp record fields >>= subsumeToExpected sp expected)
      EListComp _ body quals ->
        Just (checkListComp expected sp body quals >>= subsumeToExpected sp expected)
      -- A record construction is the application of its constructor, so
      -- the expected type goes to it as to an application. In @Ctx
      -- {useDecode = decode} :: Ctx V@ with the field type @forall a. val
      -- a => Int -> a@, the expected type gives @val@ before the check of
      -- the field. The given @V a@ of the field then solves the wanted of
      -- @decode@, as in GHC.
      ERecordCon name fields wildcard ->
        Just $ do
          let constructionSpan = knownSourceSpan (nameSourceSpan name) <|> sp
          application <- recordConApplication constructionSpan name fields wildcard
          case application of
            EApp {} -> checkApplicationSpine expected constructionSpan application >>= subsumeToExpected constructionSpan expected
            _ -> inferExprAt constructionSpan application >>= subsumeToExpected constructionSpan expected
      _ -> Nothing
    -- The annotations keep their source spans for the spine, as
    -- 'inferExprAt' keeps them.
    checkApplicationAt ambient expr = case expr of
      ESourceSpan annotation inner -> do
        (inner', ty, constraints) <- checkApplicationAt (knownSourceSpan annotation <|> ambient) inner
        pure (ESourceSpan annotation inner', ty, constraints)
      ETc annotation inner -> do
        (inner', ty, constraints) <- checkApplicationAt ambient inner
        pure (ETc annotation inner', ty, constraints)
      EParen inner -> do
        (inner', ty, constraints) <- checkApplicationAt ambient inner
        pure (EParen inner', ty, constraints)
      EPragma pragma inner -> do
        (inner', ty, constraints) <- checkApplicationAt ambient inner
        pure (EPragma pragma inner', ty, constraints)
      _ -> checkApplicationSpine expected ambient expr
    isAnnotatedApplication expr = case expr of
      ESourceSpan _ inner -> isAnnotatedApplication inner
      ETc _ inner -> isAnnotatedApplication inner
      EParen inner -> isAnnotatedApplication inner
      EPragma _ inner -> isAnnotatedApplication inner
      EApp {} -> True
      ETypeApp {} -> True
      EInfix {} -> True
      _ -> False

-- | Make an inferred expression fit its expected type, where the two
-- types are not equal but the expression is more polymorphic. This is the
-- deep subsumption of GHC, which Haskell98 and Haskell2010 turn on.
--
-- 'subsume' finds the wrapper. The expression gets a cast to the source
-- type of the wrapper, and then the wrapper. The 'ExprWrap' annotation
-- holds the wrapper, and the desugarer applies it.
--
-- When the wrapper changes nothing, the expression stays as it is. The
-- caller then relates the two types by an equality, as before.
subsumeToExpected :: Maybe SourceSpan -> TcType -> (Expr, TcType, WantedConstraints) -> TcM (Expr, TcType, WantedConstraints)
subsumeToExpected sp expected result@(expr, actualTy, cts) = do
  expectedZonked <- zonkType expected
  actualZonked <- zonkType actualTy
  (sourceTy, wrapper, wrapperCts) <- subsume sp actualZonked expectedZonked
  case wrapper of
    WpHole -> pure result
    _ -> do
      equality <- wantedDoEq sp sourceTy actualTy
      let expr' = atSpan sp (ETc (ExprWrap (TcWrapped expectedZonked wrapper)) (annotateExprCast sourceTy (ctEvVar equality) expr))
      pure (expr', expectedZonked, cts <> wrapperCts <> simpleWanted equality)

-- | Find the wrapper that changes an expression of the actual type to
-- the expected type. The two types are zonked. The result has the source
-- type of the wrapper, the wrapper, and its wanted constraints. An
-- equality must relate the source type to the actual type. The source
-- type is the expected type where the wrapper changes nothing.
--
-- The rules look only at the structure that the two types have now. A
-- meta variable that gets a function type later has no rule. GHC has the
-- same limit.
--
-- Two function types give an eta expansion. With @gcast1 :: c (t a) ->
-- Maybe (c (t' a))@, the method equation @dataCast1 = gcast1@ has the
-- expected type @(forall d. Data d => c (t d)) -> Maybe (c a)@. The
-- expression becomes @\x -> gcast1 (x \@d0)@ with a wanted @Data d0@.
--
-- An actual polytype where a type without a quantifier is expected is
-- instantiated. This also applies to the result of a function type. With
-- the field @declaration :: forall l. D l s@ of a record @T s@, the
-- selector has the type @T s -> forall l. D l s@. Where @T s -> D l0 s@
-- is expected, the expression becomes @\x -> declaration x \@l0@.
subsume :: Maybe SourceSpan -> TcType -> TcType -> TcM (TcType, TcWrapper, WantedConstraints)
subsume sp actual expected =
  case (actual, expected) of
    (TcFunTy actualArg actualRes, TcFunTy expectedArg expectedRes) -> do
      (argSource, argWrapper, argCts) <- subsumeArgument sp expectedArg actualArg
      (resSource, resWrapper, resCts) <- subsume sp actualRes expectedRes
      let wrapper = case (argWrapper, resWrapper) of
            (WpHole, WpHole) -> WpHole
            _ -> WpFun expectedArg argWrapper resWrapper
      pure (TcFunTy argSource resSource, wrapper, argCts <> resCts)
    _
      | isPolyType actual && not (isPolyType expected) -> do
          (instanceTy, typeArgs, predicates) <- instantiateSigmaType actual
          predicateCts <- mapM (predToCt sp "<expression>") predicates
          (sourceTy, wrapper, cts) <- subsume sp instanceTy expected
          equality <- wantedDoEq sp sourceTy instanceTy
          let instantiation = instantiationWrapper typeArgs (map (EvVarTerm . ctEvVar) predicateCts)
              cast = WpCast (pendingCast CastToLeft sourceTy (ctEvVar equality))
          pure (actual, wrapper `composeWrappers` cast `composeWrappers` instantiation, simpleWanteds predicateCts <> cts <> simpleWanted equality)
      | otherwise -> pure (expected, WpHole, mempty)

-- | Find the wrapper for one binder of an eta expansion. The binder has
-- the expected argument type, and the expression takes the actual
-- argument type. The result has the type of the argument that the
-- expression gets, the wrapper that changes the binder to that type, and
-- its wanted constraints.
--
-- A binder with a polytype is instantiated where the expression takes a
-- type without a quantifier.
--
-- An argument whose actual type is a meta variable is also instantiated,
-- as GHC does. In @withC = id@ with @withC :: (C T => r) -> r@, the binder
-- gets the type @r@ and a wanted @C T@. Then the meta variable of @id@ takes
-- @r@. An actual polytype that is the expected polytype gets no
-- instantiation. The equality of the two function types then relates that
-- argument as before.
--
-- An actual polytype can have a different context, with the same type
-- variables and the same body. In @withC \@ShowOrd@ with @withC :: (forall
-- a. c a => Proxy a -> r) -> r@ and @class (Show a, Ord a) => ShowOrd a@,
-- the expected argument type can be @forall a. (Show a, Ord a) => Proxy a
-- -> r@. The binder is then instantiated under the skolems and the givens
-- of the actual polytype, as an argument of a higher-rank application is.
-- The givens @ShowOrd a@ prove the wanteds @Show a@ and @Ord a@.
--
-- The body of the actual type can have a meta variable, as in the use @w xs@
-- of @w :: Rec as -> (C as => r) -> r@ at the expected type @(C (a : as1) =>
-- r) -> r@. The bodies then unify first. If the contexts also unify, the
-- equality of the function types relates the argument. Here they do not, and
-- the given @C as1@ must prove the wanted @C (a : as1)@.
subsumeArgument :: Maybe SourceSpan -> TcType -> TcType -> TcM (TcType, TcWrapper, WantedConstraints)
subsumeArgument sp binderTy actualArg
  -- The actual argument type has only a context, and the binder has no
  -- quantifier. The two bodies can still have meta variables, as the
  -- existential @t0@ of a constructor field @(t0 -> m r) -> m ()@ against
  -- @(HasCallStack => intro -> m r) -> m ()@. Unify the bodies first, as
  -- the deep skolemization of GHC does. A failed unification changes
  -- nothing, and the equality of the function types reports it.
  --
  -- A binder that is a meta variable gets no unification here. In @apply
  -- (join o1)@ with @apply :: (a -> b) -> a -> b@ and @join o1 :: (x ~ y
  -- => r) -> r@, the meta variable of @a@ must take the qualified type.
  | contextOnly,
    not (isMetaVariable binderTy),
    (_, _, actualBody) <- sigmaParts actualArg,
    actualBody /= binderTy = do
      saved <- getTcState
      unified <- unifyTypes binderTy actualBody
      case unified of
        Right () -> do
          binderTy' <- zonkType binderTy
          actualArg' <- zonkType actualArg
          if snd3 (sigmaParts actualArg') == [] || third3 (sigmaParts actualArg') /= binderTy'
            then pure (binderTy, WpHole, mempty)
            else subsumeArgument sp binderTy' actualArg'
        _ -> do
          putTcState saved
          pure (binderTy, WpHole, mempty)
  | ([], expectedPredicates@(_ : _), expectedBody) <- sigmaParts binderTy,
    ([], actualPredicates@(_ : _), actualBody) <- sigmaParts actualArg,
    actualBody /= expectedBody = do
      saved <- getTcState
      bodies <- unifyTypes expectedBody actualBody
      related <- getTcState
      contexts <- unifyTypes (TcQualTy expectedPredicates expectedBody) (TcQualTy actualPredicates actualBody)
      case (bodies, contexts) of
        (Right (), Left _) -> do
          putTcState related
          binderTy' <- zonkType binderTy
          actualArg' <- zonkType actualArg
          if third3 (sigmaParts actualArg') == third3 (sigmaParts binderTy')
            then subsumeArgument sp binderTy' actualArg'
            else pure (binderTy, WpHole, mempty)
        _ -> do
          putTcState saved
          pure (binderTy, WpHole, mempty)
  | otherContext = do
      boundary <- getUniqueBoundary
      skolemized <- pushTcLevel (skolemizeSigmaType actualArg)
      (instanceTy, typeArgs, predicates) <- instantiateSigmaType binderTy
      predicateCts <- mapM (predToCt sp "<eta>") predicates
      (abstracted, residual) <- finishHigherRankArgument sp boundary actualArg skolemized etaPlaceholder instanceTy (simpleWanteds predicateCts)
      case peelSourceSpan abstracted of
        ETc (ExprAbs abstraction) inner
          | isEtaPlaceholder inner ->
              pure (actualArg, composeWrappers (abstractionWrapper (tcAbsTypeBinders abstraction) (tcAbsEvidenceBinders abstraction)) (instantiationWrapper typeArgs (map (EvVarTerm . ctEvVar) predicateCts)), residual)
        -- A cast under the givens has no place in an eta
        -- argument. The equality of the function types then
        -- relates the argument as before.
        _ -> pure (binderTy, WpHole, mempty)
  | isPolyType binderTy && not (isPolyType actualArg) = do
      (instanceTy, typeArgs, predicates) <- instantiateSigmaType binderTy
      predicateCts <- mapM (predToCt sp "<eta>") predicates
      pure (instanceTy, instantiationWrapper typeArgs (map (EvVarTerm . ctEvVar) predicateCts), simpleWanteds predicateCts)
  | otherwise = pure (binderTy, WpHole, mempty)
  where
    -- The two polytypes have the same type variables and the same body,
    -- but not the same context.
    otherContext =
      case (sigmaParts binderTy, sigmaParts actualArg) of
        ((expectedBinders, expectedPredicates, expectedBody), (actualBinders, actualPredicates, actualBody)) ->
          let renaming = Map.fromList [(tvUnique actualBinder, TcTyVar expectedBinder) | (expectedBinder, actualBinder) <- zip expectedBinders actualBinders]
              rename = applySubst renaming
           in isPolyType actualArg
                && length expectedBinders == length actualBinders
                && rename actualBody == expectedBody
                && rename (TcQualTy actualPredicates actualBody) /= TcQualTy expectedPredicates expectedBody
    contextOnly =
      case sigmaParts actualArg of
        ([], _ : _, _) -> not (isPolyType binderTy)
        _ -> False
    isMetaVariable ty = case ty of
      TcMetaTv _ -> True
      _ -> False
    snd3 (_, middle, _) = middle
    third3 (_, _, final) = final
    sigmaParts ty = case ty of
      TcForAllTy binder body -> let (binders, predicates, inner) = sigmaParts body in (binder : binders, predicates, inner)
      TcQualTy predicates body -> let (binders, more, inner) = sigmaParts body in (binders, predicates <> more, inner)
      _ -> ([], [], ty)
    peelSourceSpan inner = case inner of
      ESourceSpan _ rest -> peelSourceSpan rest
      _ -> inner
    -- The argument of 'finishHigherRankArgument' only carries its
    -- abstraction back. The desugarer never sees it.
    etaPlaceholder = EQuasiQuote Nothing "" "<eta>"
    isEtaPlaceholder inner = inner == etaPlaceholder

-- | Give lambda parameters their expected types before the body check.
checkLambda :: TcType -> Maybe SourceSpan -> [Pattern] -> Expr -> TcM (Expr, TcType, WantedConstraints)
checkLambda expected sp patterns body = do
  expectedParts <- splitExpected expected patterns
  polyArity <- arityBeforePolyType expected patterns
  case (expectedParts, polyArity) of
    -- The expected type has a quantifier before the last pattern, as
    -- @forall c. c -> b@ of @Int -> forall c. c -> b@ for @\x y -> e@.
    -- The patterns after the quantifier are an inner lambda, as GHC
    -- skolemizes the quantifier between the two patterns. The inner
    -- lambda is then the body of a polytype, which the check below
    -- skolemizes.
    (Nothing, Just arity) ->
      let (outer, inner) = splitAt arity patterns
       in checkLambda expected sp outer (atSpan sp (ELambdaPats Nothing inner body))
    (Nothing, Nothing) -> inferLambda sp patterns body
    (Just (argumentTypes, resultType), _) -> do
      pushTcLevel $ do
        patternCheck <- checkFunctionPatterns sp (zip patterns argumentTypes)
        zonkedResultType <- zonkType resultType
        -- A result type with a quantifier, as @forall c. c -> a@ of @Int ->
        -- forall c. c -> a@, is skolemized, and the body is checked against
        -- its body. GHC does the same. The derived Functor instances of
        -- deriving-compat have such a lambda in a constructor argument.
        (body'', constraints) <-
          if isPolyType zonkedResultType
            then do
              (body', bodyConstraints) <-
                withPatternScope patternCheck (checkHigherRankArgument (exprSpan body) zonkedResultType body)
              constraints <- solvePatternBranch sp patternCheck bodyConstraints
              pure (body', constraints)
            else do
              (body', bodyType, bodyConstraints) <-
                withPatternScope patternCheck (checkExpr resultType body)
              equality <- wantedDoEq sp resultType bodyType
              constraints <- solvePatternBranch sp patternCheck (bodyConstraints <> simpleWanted equality)
              pure (annotateExprCast resultType (ctEvVar equality) body', constraints)
        let functionType = foldr TcFunTy resultType argumentTypes
            patterns' = zipWith (annotateLambdaPattern (pcBindings patternCheck)) argumentTypes (pcPatterns patternCheck)
            lambda = atSpan sp (ELambdaPats (Just functionType) patterns' body'')
        pure (lambda, functionType, constraints)
  where
    splitExpected ty patterns' = splitExpectedFrom (0 :: Int) ty patterns'
    splitExpectedFrom _ ty [] = pure (Just ([], ty))
    splitExpectedFrom count ty (_ : rest) = do
      zonked <- zonkType ty
      case zonked of
        TcFunTy argument result -> do
          remaining <- splitExpectedFrom (count + 1) result rest
          pure (fmap (Bifunctor.first (argument :)) remaining)
        -- The expected type gives the first arrows, and an unknown type
        -- follows them, as @(forall t. Maybe t) -> r@ for @\_ a -> e@. The
        -- unknown type must be a function type. If the check infers the
        -- lambda, the first parameter does not get its polytype.
        TcMetaTv meta | count > 0 -> do
          argument <- freshMetaTv
          result <- freshMetaTv
          writeMetaTv meta (TcFunTy argument result)
          remaining <- splitExpectedFrom (count + 1) result rest
          pure (fmap (Bifunctor.first (argument :)) remaining)
        _ -> pure Nothing
    -- The number of arrows before a polytype, when that polytype comes
    -- before the last pattern and after at least one pattern.
    arityBeforePolyType ty = go 0 ty
      where
        go :: Int -> TcType -> [Pattern] -> TcM (Maybe Int)
        go _ _ [] = pure Nothing
        go count current (_ : rest) = do
          zonked <- zonkType current
          case zonked of
            TcFunTy _ result -> go (count + 1) result rest
            _
              | count > 0 && isPolyType zonked -> pure (Just count)
              | otherwise -> pure Nothing

checkRhs :: TcType -> Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
checkRhs expected rhs = case rhs of
  UnguardedRhs annotations rhsInfos expression Nothing -> do
    (expression', ty, constraints) <- checkExpr expected expression
    pure (UnguardedRhs annotations rhsInfos expression' Nothing, ty, constraints)
  UnguardedRhs annotations rhsInfos expression (Just declarations) -> do
    (declarations', expression', ty, constraints) <- checkLocalDecls inferExpr expected declarations (checkExpr expected expression)
    pure (UnguardedRhs annotations rhsInfos expression' (Just declarations'), ty, constraints)
  -- A guarded body gets the expected type, as an unguarded body does.
  GuardedRhss annotations rhsInfos guardedRhss Nothing -> do
    (guardedRhss', ty, constraints) <- checkGuardedRhss inferExpr (checkExpr expected) expected guardedRhss
    pure (GuardedRhss annotations rhsInfos guardedRhss' Nothing, ty, constraints)
  GuardedRhss annotations rhsInfos guardedRhss (Just declarations) -> do
    (declarations', guardedRhss', ty, constraints) <-
      checkLocalDecls inferExpr expected declarations (checkGuardedRhss inferExpr (checkExpr expected) expected guardedRhss)
    pure (GuardedRhss annotations rhsInfos guardedRhss' (Just declarations'), ty, constraints)

-- | Whether 'checkExpr' gives the expected type to this expression.
-- Keep this list of constructors the same as the list in 'checkExpr'.
checksExpectedResult :: Expr -> Bool
checksExpectedResult expression = case expression of
  ESourceSpan _ inner -> checksExpectedResult inner
  ETc _ inner -> checksExpectedResult inner
  EParen inner -> checksExpectedResult inner
  EPragma _ inner -> checksExpectedResult inner
  ECase {} -> True
  EMultiWayIf {} -> True
  ELetDecls {} -> True
  EDo _ _ flavor -> isMonadicDoFlavor flavor
  ELambdaPats {} -> True
  ELambdaCase {} -> True
  ELambdaCases {} -> True
  -- An overloaded list does not give the expected type to its list.
  EList _ _ method _ -> isNothing method
  _ -> False

-- | Split an expected type into the given number of argument types and a
-- result type. The result is 'Nothing' if the zonked type has fewer arrows.
splitExpectedFunction :: Int -> TcType -> TcM (Maybe ([TcType], TcType))
splitExpectedFunction count ty
  | count <= 0 = pure (Just ([], ty))
  | otherwise = do
      zonked <- zonkType ty
      case zonked of
        TcFunTy argument result -> do
          remaining <- splitExpectedFunction (count - 1) result
          pure (fmap (Bifunctor.first (argument :)) remaining)
        _ -> pure Nothing

inferCase :: Maybe SourceSpan -> Expr -> [CaseAlt Expr] -> TcM (Expr, TcType, WantedConstraints)
inferCase sp scrutinee alts = do
  (scrutinee', scrutTy, scrutCts) <- inferExpr scrutinee
  prepareScrutinee (wcSimple scrutCts)
  resTy <- freshMetaTv
  (alts', altCts) <- inferCaseAlts sp scrutTy resTy alts
  pure (atSpan sp (ECase (Just resTy) scrutinee' alts'), resTy, scrutCts <> altCts)

-- | Record construction is constructor application with the arguments in
-- field declaration order.
inferRecordCon :: Maybe SourceSpan -> Name -> [RecordField Expr] -> Bool -> TcM (Expr, TcType, WantedConstraints)
inferRecordCon sp name fields wildcard =
  recordConApplication sp name fields wildcard >>= inferExprAt sp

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

-- | A record update is a case expression. Each alternative matches one
-- head that has every updated field and rebuilds it with the new field
-- values. A record pattern synonym is one such head, and it has exactly
-- one alternative.
inferRecordUpdate :: Maybe SourceSpan -> Expr -> [RecordField Expr] -> TcM (Expr, TcType, WantedConstraints)
inferRecordUpdate = inferRecordUpdateWith Nothing

-- | A record update with an optional expected type. When the type of the
-- record is not yet known, the data type of the expected type selects the
-- heads, as GHC does with the type that the context pushes in. An update
-- keeps the data type, and it can change only its parameters.
inferRecordUpdateWith :: Maybe TcType -> Maybe SourceSpan -> Expr -> [RecordField Expr] -> TcM (Expr, TcType, WantedConstraints)
inferRecordUpdateWith expected ambient record fields =
  -- An update without a span of its own gets the span of its record, so
  -- that its diagnostics and its annotation have a location.
  recordUpdateAt expected (ambient <|> leadingSpan record) record fields

-- | The span of the first part of an expression that has one. A checked
-- argument can come without its own span.
leadingSpan :: Expr -> Maybe SourceSpan
leadingSpan expr = case expr of
  ESourceSpan annotation inner -> knownSourceSpan annotation <|> leadingSpan inner
  ETc _ inner -> leadingSpan inner
  EParen inner -> leadingSpan inner
  EPragma _ inner -> leadingSpan inner
  ERecordUpd record _ -> leadingSpan record
  EApp function _ -> leadingSpan function
  _ -> Nothing

recordUpdateAt :: Maybe TcType -> Maybe SourceSpan -> Expr -> [RecordField Expr] -> TcM (Expr, TcType, WantedConstraints)
recordUpdateAt expected sp record fields = do
  (record', recordTy, recordCts) <- inferExprAt sp record
  zonked <- zonkType recordTy
  zonkedExpected <- traverse zonkType expected
  let selection = case (zonked, zonkedExpected) of
        (TcTyCon {}, _) -> zonked
        (_, Just expectedTy@(TcTyCon {})) -> expectedTy
        _ -> zonked
  heads <- recordUpdateHeads sp (Just selection) fields
  alts <- mapM (updateAlternative . fst) heads
  (resTy, shapeCts) <- updateResultType (mapM snd heads) recordTy
  (alts', altCts) <- inferCaseAlts sp recordTy resTy alts
  pure (atSpan sp (ECase (Just resTy) record' alts'), resTy, recordCts <> simpleWanteds shapeCts <> altCts)
  where
    updatedLabels = map recordFieldLabel fields
    -- A record update can change a type parameter only when the parts of
    -- the constructor that the update keeps do not name it, as in GHC.
    -- These parts are the context and the fields that the update does not
    -- give. The constructor @forall fm. (fs ~ Flags fm) => SB {...}@ of
    -- @what4@ keeps @fs@. Without this rule, the rebuilt constructor gives
    -- the result the type @Flags fm@, and @fm@ escapes its branch.
    updateResultType :: Maybe [DataConInfo] -> TcType -> TcM (TcType, [Ct])
    updateResultType constructors scrutineeType =
      case constructors of
        Just cons@(con : _)
          | TcTyConApp tyCon kindArguments arguments <- dciResTy con,
            Just universals <- mapM argumentVariable arguments,
            kept <- filter (keptBy cons universals) universals,
            not (null kept) -> do
              -- A kind variable, as @k@ in @CtxEmbedding (ctx :: Ctx k)@,
              -- is the same in the scrutinee and in the result.
              let kindVariables =
                    nubBy
                      sameTyVar
                      [ variable
                      | ty <- kindArguments <> map tvKind universals,
                        variable <- tyVarsIn ty,
                        not (any (sameTyVar variable) universals)
                      ]
              kindValues <- forM kindVariables $ \variable -> (tvUnique variable,) <$> freshMetaTvOfKind (tvKind variable)
              let kindSubst = Map.fromList kindValues
                  kindArguments' = map (applySubst kindSubst) kindArguments
              (inputs, outputs) <- instantiateParameters kindSubst universals (\universal -> any (sameTyVar universal) kept)
              -- The branches need the kept parameters, so the scrutinee
              -- type is unified before they are checked. A given equality can
              -- prove a pair that does not unify. In a branch of a GADT match
              -- with the given @r ~ T a@, the record can have the type @r@.
              -- The solver then decides the pair under the givens.
              underEqualityGiven <- any isEqualityGiven <$> getGivenPredicates
              let recordType = TcTyConApp tyCon kindArguments' inputs
              deferred <-
                if underEqualityGiven
                  then unifyDeferringUnderGivens sp scrutineeType recordType
                  else unifyDeferring sp (AppOrigin sp) scrutineeType recordType
              shapeCts <- forM deferred $ \(left, right) -> do
                ev <- freshEvVar
                pure (mkWantedCt (EqPred left right) ev (AppOrigin sp) sp)
              pure (TcTyConApp tyCon kindArguments' outputs, shapeCts)
        _ -> (,[]) <$> freshMetaTv
    tyVarsIn ty = case ty of
      TcTyVar variable -> variable : tyVarsIn (tvKind variable)
      TcMetaTv _ -> []
      TcArrowTy -> []
      TcTyLit _ -> []
      TcKindedTyCon _ kindArgs -> concatMap tyVarsIn kindArgs
      TcTyConApp _ kindArgs args -> concatMap tyVarsIn (kindArgs <> args)
      TcFunTy a b -> tyVarsIn a <> tyVarsIn b
      TcForAllTy _ body -> tyVarsIn body
      TcQualTy _ body -> tyVarsIn body
      TcAppTy f a -> tyVarsIn f <> tyVarsIn a
    argumentVariable argument = case argument of
      TcTyVar variable -> Just variable
      _ -> Nothing
    keptBy cons universals universal =
      any (\other -> typeMentionsTyVar universal (tvKind other)) universals
        || any (keptByConstructor universal) cons
    keptByConstructor universal con =
      any (predMentions universal) (dciTheta con)
        || any (typeMentionsTyVar universal . dcfiType) [field | field <- dciFields con, maybe True (`notElem` updatedLabels) (dcfiLabel field)]
    predMentions universal predicate = case predicate of
      ClassPredApp _ classKindArguments arguments -> any (typeMentionsTyVar universal) (classKindArguments <> arguments)
      EqPred left right -> typeMentionsTyVar universal left || typeMentionsTyVar universal right
      QuantifiedPred _ antecedents consequent -> any (predMentions universal) (consequent : antecedents)
      IParamPred _ payload -> typeMentionsTyVar universal payload
      IrredPred constraint -> typeMentionsTyVar universal constraint
    -- A fresh meta variable for each parameter of the scrutinee, and the
    -- same or a fresh one for each parameter of the result.
    instantiateParameters kindSubst universals isKept = go kindSubst kindSubst universals
      where
        go _ _ [] = pure ([], [])
        go inputSubst outputSubst (universal : rest) = do
          input <- freshMetaTvOfKind (applySubst inputSubst (tvKind universal))
          output <-
            if isKept universal
              then pure input
              else freshMetaTvOfKind (applySubst outputSubst (tvKind universal))
          (inputs, outputs) <- go (Map.insert (tvUnique universal) input inputSubst) (Map.insert (tvUnique universal) output outputSubst) rest
          pure (input : inputs, output : outputs)
    updateAlternative :: RecordHead -> TcM (CaseAlt Expr)
    updateAlternative head' = do
      let labels = rhFields head'
      -- A binder takes the label of its field, so the code is easier to read.
      -- The binder is resolved by its unique, so it does not hide a variable
      -- with the same name in an updated value.
      binders <- zipWithM (\index label -> synthesizedRecordLocal (fromMaybe ("$field" <> T.pack (show index)) (mfilter isVariableLabel label))) [1 :: Int ..] labels
      let conSyntax = recordHeadNameSyntax head'
          argument label binder =
            case [recordFieldValue occurrence | occurrence <- fields, Just (recordFieldLabel occurrence) == label] of
              value : _ -> value
              [] -> EVar (qualifyName Nothing binder)
          body = foldl EApp (EVar conSyntax) (zipWith argument labels binders)
      pure (CaseAlt noSourceSpan (PCon conSyntax [] (map PVar binders)) (UnguardedRhs noSourceSpan [] body Nothing))

-- | Whether a record label is a variable identifier, and not an operator.
isVariableLabel :: Text -> Bool
isVariableLabel label =
  case T.uncons label of
    Just (first, _) -> isLower first || first == '_'
    Nothing -> False

inferLambdaCases :: Maybe SourceSpan -> [LambdaCaseAlt] -> TcM (Expr, TcType, WantedConstraints)
inferLambdaCases sp alts = do
  argTys <- mapM (const freshMetaTv) [1 .. lambdaCasesArity alts]
  resTy <- freshMetaTv
  lambdaCasesWith sp argTys resTy alts

lambdaCasesArity :: [LambdaCaseAlt] -> Int
lambdaCasesArity alts = maximum (0 : map (length . lambdaCaseAltPats) alts)

-- | Check a @\\cases@ expression with known argument and result types.
lambdaCasesWith :: Maybe SourceSpan -> [TcType] -> TcType -> [LambdaCaseAlt] -> TcM (Expr, TcType, WantedConstraints)
lambdaCasesWith sp argTys resTy alts = do
  results <- mapM (inferLambdaCaseAlt sp argTys resTy) alts
  let alts' = map fst results
      cts = foldMap snd results
  -- The desugarer reads the type of the function from this annotation. The
  -- body of an alternative with a GADT pattern has a cast onto the result
  -- type, thus its own type can be different.
  let funTy = foldr TcFunTy resTy argTys
  pure (ELambdaCases (Just funTy) alts', funTy, cts)

inferCaseAlts :: Maybe SourceSpan -> TcType -> TcType -> [CaseAlt Expr] -> TcM ([CaseAlt Expr], WantedConstraints)
inferCaseAlts _sp _scrutTy _resTy [] = pure ([], mempty)
inferCaseAlts sp scrutTy resTy alternatives = do
  results <- mapM inferAlt alternatives
  pure (map fst results, foldMap snd results)
  where
    inferAlt (CaseAlt altAnns pat rhs) = do
      let altSp = knownSourceSpan altAnns
          branchSp = (<|>) altSp sp
      pushTcLevel $ do
        patCheck <- checkPattern branchSp pat scrutTy
        (rhs', rhsTy, rhsCts) <- withPatternScope patCheck (checkRhs resTy rhs)
        resultEv <- freshEvVar
        let rhsSp = rhsExprSpan rhs <|> branchSp
            resultCt =
              mkWantedEqCt
                TypeTrace
                  { typeTraceType = rhsTy,
                    typeTraceRole = ActualType,
                    typeTraceOrigin = ExpressionTypeOrigin rhsSp
                  }
                TypeTrace
                  { typeTraceType = resTy,
                    typeTraceRole = ExpectedType,
                    typeTraceOrigin = ConstraintTypeOrigin (CaseBranchOrigin branchSp)
                  }
                resultEv
                (CaseBranchOrigin rhsSp)
                rhsSp
            pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
        remainingCts <- solvePatternBranch branchSp patCheck (rhsCts <> simpleWanted resultCt)
        -- A constructor pattern can refine the result through its givens, so
        -- the alternative casts its body like a function equation does.
        pure (CaseAlt altAnns pat' (annotateRhsCast resTy resultEv rhs'), remainingCts)

inferLambdaCaseAlt :: Maybe SourceSpan -> [TcType] -> TcType -> LambdaCaseAlt -> TcM (LambdaCaseAlt, WantedConstraints)
inferLambdaCaseAlt sp argTys resTy alt = do
  let pats = lambdaCaseAltPats alt
      rhs = lambdaCaseAltRhs alt
  pushTcLevel $ do
    patCheck <- checkFunctionPatterns sp (zip pats argTys)
    (rhs', rhsTy, rhsCts) <- withPatternScope patCheck (checkRhs resTy rhs)
    ev <- freshEvVar
    let pats' = map (annotatePatternBindings (pcBindings patCheck)) (pcPatterns patCheck)
        rhsCt = mkWantedCt (EqPred rhsTy resTy) ev (AppOrigin sp) sp
    remainingCts <- solvePatternBranch sp patCheck (rhsCts <> simpleWanted rhsCt)
    pure (alt {lambdaCaseAltPats = pats', lambdaCaseAltRhs = annotateRhsCast resTy ev rhs'}, remainingCts)


-- | An application spine is a head and the frames applied to it, from the
-- head outwards. A source span, a parenthesis, or a pragma between the
-- head and an argument is a frame, so @(f x) y@ is one spine and the
-- quick look at @y@ can use what @x@ revealed.
data SpineFrame
  = SpineValueArg (Maybe SourceSpan) Expr
  | -- | The right operand of an infix operator. The frame rebuilds the
    -- infix node, so the partial application cannot be instantiated.
    SpineInfixRhs (Maybe SourceSpan) Expr
  | SpineTypeArg (Maybe SourceSpan) Type
  | SpineParen
  | SpinePragma Pragma
  | SpineAnn SourceSpan

data SpineHead
  = SpineHeadExpr Expr
  | -- | An infix operator. Its operands are the first two frames.
    SpineHeadOperator (Maybe SourceSpan) Name

collectSpine :: Maybe SourceSpan -> Expr -> (SpineHead, [SpineFrame])
collectSpine = go []
  where
    go frames sp expr =
      case expr of
        ESourceSpan ann inner
          | Just nodeSpan <- knownSourceSpan ann ->
              go (SpineAnn ann : frames) (Just nodeSpan) inner
        EApp fun arg -> go (SpineValueArg sp arg : frames) sp fun
        ETypeApp fun tyArg -> go (SpineTypeArg sp tyArg : frames) sp fun
        EParen inner -> go (SpineParen : frames) sp inner
        EPragma pragma inner -> go (SpinePragma pragma : frames) sp inner
        -- GHC types @f $ x@ as the application @f x@. Thus the argument
        -- can have an unlifted type, as in @wordToWord32# $ case ...@,
        -- and the function can have a type of higher rank, as in @runST $
        -- do ...@. The type of @$@ itself permits only a lifted argument.
        EInfix lhs op rhs
          | isDollarOperator op -> go (SpineValueArg sp rhs : frames) sp lhs
          | otherwise ->
              (SpineHeadOperator sp op, SpineValueArg sp lhs : SpineInfixRhs sp rhs : frames)
        _ -> (SpineHeadExpr expr, frames)

-- | Change each required type argument of an application into a visible type
-- application. With @f :: forall k. forall (a :: k) -> Int@, the application
-- @f t@ is the same as @f \@_ \@t@.
--
-- The argument is a type variable, a constructor, a string, a natural
-- number, a type after the keyword @type@, or an application, a list, a
-- tuple, a function type or a kind signature of these.
--
-- An infix application with a required type argument becomes a prefix
-- application: @a =: v@ is @(=:) \@a v@.
requiredTypeFrames :: SpineHead -> [SpineFrame] -> TcM (SpineHead, [SpineFrame])
requiredTypeFrames spineHead frames =
  case spineHead of
    SpineHeadExpr (EVar name) -> namedFrames name frames
    SpineHeadOperator _ name -> namedFrames name (map prefixFrame frames)
    _ -> unchanged
  where
    unchanged = pure (spineHead, frames)
    prefixFrame frame =
      case frame of
        SpineInfixRhs sp argument -> SpineValueArg sp argument
        _ -> frame
    namedFrames name prefixFrames =
      case nameResolved name of
        Just resolved -> do
          required <- headRequiredTypeArguments name (resolutionTarget resolved)
          if null required then unchanged else (SpineHeadExpr (EVar name),) . typeArgumentsFirst <$> go required 0 0 prefixFrames
        Nothing -> unchanged
    -- Each frame has a mark: 'True' for a type argument that comes from a
    -- required type argument.
    -- A visible type application of a data constructor gives the visible
    -- binders of the constructor, which can be other binders than the
    -- specified binders of its scheme (see 'visibleTypeArgs'). Thus the
    -- type index of a required argument is its place between them.
    headRequiredTypeArguments name target
      | nameType name `elem` [NameConId, NameConSym] = do
          binder <- lookupResolvedTerm (nameToText name) target
          case binder of
            Just (TcIdBinder scheme@(ForAll _ _ body) _) -> do
              visible <- constructorVisibleTyVars target body
              pure [(slot, index) | (index, tyVar) <- zip [0 ..] (fromMaybe (typeSchemeSpecified scheme) visible), Just slot <- [tvRequiredSlot tyVar]]
            _ -> pure []
      | otherwise = lookupRequiredTypeArguments target
    go _ _ _ [] = pure []
    go required position typeIndex (frame : rest) =
      case frame of
        SpineTypeArg {} -> ((False, frame) :) <$> go required position (typeIndex + 1) rest
        SpineValueArg sp argument
          | Just index <- lookup position required -> do
              ty <- maybe (TWildcard <$ emitError sp unsupported) pure (typeOfArgument argument)
              (map (True,) (replicate (index - typeIndex) (SpineTypeArg sp TWildcard) <> [SpineTypeArg sp ty]) <>)
                <$> go required (position + 1) (index + 1) rest
          | otherwise -> ((False, frame) :) <$> go required (position + 1) typeIndex rest
        SpineInfixRhs {} -> ((False, frame) :) <$> go required (position + 1) typeIndex rest
        _ -> ((False, frame) :) <$> go required position typeIndex rest
    -- The scheme of the function has all its binders at the front. Thus
    -- the type argument of @Int -> forall a -> a@ comes before the value
    -- argument: @f 1 t@ is @f \@t 1@.
    typeArgumentsFirst marked =
      let (front, back) = break (isValueFrame . snd) marked
       in map snd front <> [frame | (True, frame) <- back] <> [frame | (False, frame) <- back]
    isValueFrame frame =
      case frame of
        SpineValueArg {} -> True
        SpineInfixRhs {} -> True
        _ -> False
    unsupported = OtherError "unsupported: a required type argument can only be a name, a literal, a type after the keyword type, or an application, a list, a tuple, a function type or a kind signature of these"
    typeOfArgument argument =
      case argument of
        ESourceSpan _ inner -> typeOfArgument inner
        EParen inner -> typeOfArgument inner
        ETypeSyntax _ ty -> Just ty
        -- The parser gives the arrow of @(a -> b)@ in a term as the arrow
        -- of a view pattern.
        EViewPat domain result -> TFun ArrowUnrestricted <$> typeOfArgument domain <*> typeOfArgument result
        ETypeSig inner kind -> (`TKindSig` kind) <$> typeOfArgument inner
        EApp function inner -> TApp <$> typeOfArgument function <*> typeOfArgument inner
        EInfix left name right | nameType name `elem` [NameConId, NameConSym] -> typeOfArgument (EApp (EApp (EVar name) left) right)
        EList _ name _ elements -> TList name Promoted <$> mapM typeOfArgument elements
        ETuple _ name Boxed elements -> TTuple name Boxed Promoted <$> mapM (typeOfArgument =<<) elements
        EString _ _ value text -> Just (TTypeLit (TypeLitSymbol value text))
        EInt _ _ value TInteger text -> Just (TTypeLit (TypeLitInteger value text))
        EVar name | nameType name `elem` [NameConId, NameConSym] -> Just (TCon name Promoted)
        EVar name | Nothing <- nameQualifier name -> Just (TVar (mkUnqualifiedName (nameType name) (nameText name)))
        _ -> Nothing

-- | Whether an argument's type is known without inferring it: the
-- argument is a variable, an application of a variable, or an expression
-- with a type signature. The quick look reads such an argument before any
-- argument is checked, so a later rank-2 argument sees the instantiation
-- it fixes: in @gdeciding (Proxy :: Proxy Eq) (\b -> b == b)@ the given
-- @q b@ of the lambda is @Eq b@ only after the signature fixes @q@.
isGuardedArgument :: Expr -> Bool
isGuardedArgument expr =
  case expr of
    EVar {} -> True
    ETypeSig {} -> True
    EApp fun _ -> isGuardedArgument fun
    ETypeApp fun _ -> isGuardedArgument fun
    EInfix {} -> True
    ESectionL {} -> True
    ESectionR {} -> True
    EParen inner -> isGuardedArgument inner
    EPragma _ inner -> isGuardedArgument inner
    ESourceSpan ann inner
      | Just _ <- knownSourceSpan ann -> isGuardedArgument inner
    _ -> False

-- | A value argument after the quick look, before it is checked.
data ArgState
  = ArgDeferred Expr
  | -- | The argument was inferred by the quick look. The unique boundary
    -- was taken before the inference, for the escape check.
    ArgInferred Unique Expr TcType WantedConstraints

data ArgPlan = ArgPlan
  { argPlanSpan :: Maybe SourceSpan,
    -- | The instantiation of the function's polymorphic type before this
    -- argument, with its wanted constraints.
    argPlanInstantiation :: Maybe (TcAnnotation, [Ct]),
    -- | The wanted equality that gives an unknown function type an arrow.
    argPlanArrowCts :: [Ct],
    -- | The arrow type the function is cast to, and the evidence of the
    -- equality that proves the cast. Only set when the function's type was
    -- not already an arrow.
    argPlanArrowCast :: Maybe (TcType, EvVar),
    argPlanExpected :: TcType,
    argPlanArgument :: ArgState,
    argPlanIsInfixRhs :: Bool
  }

data SpineStep
  = StepArg ArgPlan
  | StepTypeArg Type [Ct]
  | StepParen
  | StepPragma Pragma
  | StepAnn SourceSpan

-- | Infer an application spine.
--
-- The head is instantiated once. Its fresh meta-variables are the
-- instantiation variables of the spine. A first pass over the frames
-- (the plan) walks the function type, infers the guarded arguments, and
-- quick-look-unifies their types with the expected argument types, which
-- may bind an instantiation variable to a polytype. A second pass checks
-- every argument against its zonked expected type: an argument whose
-- expected type is a polytype is checked against it, any other argument
-- is inferred and equated. The checked nodes rebuild the source shape.
inferApplicationSpine :: Maybe SourceSpan -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferApplicationSpine = applicationSpine Nothing

-- | Check an application spine against the type that its place expects.
--
-- An argument of a qualified type, such as @c => r@, is checked under its
-- givens. The result type of the spine can fix the types in the argument
-- type. Then the quick look binds them from the expected type before the
-- arguments are checked. If it did not, the argument would fix them
-- outside of the givens.
checkApplicationSpine :: TcType -> Maybe SourceSpan -> Expr -> TcM (Expr, TcType, WantedConstraints)
checkApplicationSpine expected = applicationSpine (Just expected)

applicationSpine :: Maybe TcType -> Maybe SourceSpan -> Expr -> TcM (Expr, TcType, WantedConstraints)
applicationSpine expected ambient expr = do
  (spineHead, frames) <- uncurry requiredTypeFrames (collectSpine ambient expr)
  (headExpr, headTy, rawHeadCts, headTypeArgs, headInstantiationArgs) <-
    case spineHead of
      SpineHeadExpr headSyntax -> do
        (headExpr, headTy, headCts) <- inferExprAt ambient headSyntax
        typeArgs <-
          if any isTypeArgFrame frames
            then visibleTypeArgs headExpr
            else pure (pendingTypeArgs headExpr)
        pure (headExpr, headTy, headCts, typeArgs, instantiatedTypeArgs headExpr)
      SpineHeadOperator sp op -> do
        (op', opTy, opCts) <- inferOperator sp op
        pure (EVar op', opTy, simpleWanteds opCts, nameTypeArgs op', nameTypeArgs op')
  -- Each type argument of the instantiation is an instantiation variable,
  -- also an inferred one, as in GHC. A visible type application cannot
  -- give an inferred argument, but the quick look can. The GADT
  -- constructor @HCons :: e -> HList l -> HList (e ': l)@ has the inferred
  -- result index @l0@ with the given @l0 ~ (e ': l)@. The quick look of
  -- the result type must bind @l0@. Then the look at the equality fixes
  -- the field types before an argument is checked.
  let instantiationVariables = IntSet.fromList (map uniqueKey (concatMap typeMetaVariables headInstantiationArgs))
      -- The value arguments of the spine reach the nested contexts of the
      -- head, see 'ctNestedDepth'.
      headCts = applyValueArguments (length (filter isValueArgFrame frames)) rawHeadCts
      isValueArgFrame frame = case frame of
        SpineValueArg {} -> True
        SpineInfixRhs {} -> True
        _ -> False
      -- A data constructor gets its result type from the expected type
      -- before its arguments are checked, as in GHC. In @Just (CustomEq
      -- HRefl)@ under the givens of a GADT match, the expected @Maybe
      -- (CustomEq m1 m2)@ gives the argument the rigid @m1@ and @m2@.
      -- Otherwise the field @t1 ~ t2 => HEq m1 m2@ of @CustomEq@ fixes the
      -- kinds @t1 := t2@ without the given, and the branch fails.
      --
      -- An application with @$@ is an application, as in GHC: @Just $
      -- Left $ CustomEq HRefl@ is @Just (Left (CustomEq HRefl))@. The
      -- spine of @$@ is the spine of an application, see 'collectSpine'.
      constructorHead = case spineHead of
        SpineHeadExpr headSyntax -> isConstructorArgument headSyntax
        SpineHeadOperator {} -> False
  -- Fix the result before a guarded argument can fix it outside the
  -- givens of a later lambda or do block.
  -- An expression is checked against a qualified type under its givens,
  -- thus the body of that type is what the result must have.
  case (qualifiedBody <$> expected, spineResultType headTy frames) of
    (Just expectedTy, Just resultType)
      | not (isPolyType expectedTy),
        any frameNeedsExpectedType frames || spineHasQualifiedParameter headTy frames || constructorHead -> do
          quickLookUnify instantiationVariables expectedTy resultType
          -- A GADT constructor relates its result to its fields by an
          -- equality: @(:*) :: (ys ~ (x ': xs)) => f x -> NP f xs -> NP f
          -- ys@. The result type only fixes @ys@. A look at the equality
          -- then fixes @x@ and @xs@ before a field is checked.
          forM_ [(left, right) | ct <- wcSimple headCts, EqPred left right <- [ctPred ct]] $
            uncurry (quickLookUnify instantiationVariables)
    _ -> pure ()
  (steps, resultTy, spineVariables) <- planSpine (qualifiedBody <$> expected) instantiationVariables headTypeArgs headTy frames
  -- An expected type with a quantifier gets no look. Its body mentions the
  -- bound variables, and the result type must not get them. In @useB (mk
  -- cust)@ with @mk :: (forall a. C a => Maybe a) -> (forall b. C b => b)@,
  -- the look gave @b := forall d. C d => d@. The second pass skolemizes the
  -- expected type, and then it relates the two types.
  case expected of
    Just expectedTy | not (isPolyType (qualifiedBody expectedTy)) -> do
      qualified <- anyM qualifiedArgument steps
      let guided = any guidedArgument steps
      when (qualified || (guided && not (isPolyType expectedTy))) (quickLookUnify spineVariables expectedTy resultTy)
    _ -> pure ()
  (expr', stepCts) <- checkSpineSteps headExpr steps
  -- An application with a polymorphic result, for example a record field
  -- of higher rank applied to its record, is instantiated like a variable.
  -- A quick look at it as an argument then binds an instantiation variable
  -- to the instantiated type, not to the polytype.
  zonkedResultTy <- zonkType resultTy
  if isPolyType zonkedResultTy
    then do
      let sp = exprSpan expr <|> ambient
      (instantiated, typeArgs, predicates) <- instantiateSigmaType zonkedResultTy
      cts <- mapM (predToCt sp "<application>") predicates
      let pending = pendingAnnotation instantiated typeArgs (map ctEvVar cts) []
      pure (instantiateExprAt sp pending expr', instantiated, headCts <> stepCts <> simpleWanteds cts)
    else pure (expr', resultTy, headCts <> stepCts)

-- | The body of a qualified type, as @OrderingF c d@ of @a ~ b =>
-- OrderingF c d@. A quantified type stays as it is: its body mentions the
-- bound variables.
qualifiedBody :: TcType -> TcType
qualifiedBody ty = case ty of
  TcQualTy _ body -> qualifiedBody body
  _ -> ty

guidedArgument :: SpineStep -> Bool
guidedArgument (StepArg plan) = case argPlanArgument plan of
  ArgDeferred argument -> checksExpectedResult argument
  ArgInferred {} -> False
guidedArgument _ = False

frameNeedsExpectedType :: SpineFrame -> Bool
frameNeedsExpectedType (SpineValueArg _ argument) = containsCheckedArgument argument
frameNeedsExpectedType (SpineInfixRhs _ argument) = containsCheckedArgument argument
frameNeedsExpectedType _ = False

-- | Whether an argument checks against its expected type, or is an
-- application that has such an argument. In @Comp . (\ns -> case ns of Z
-- fx -> Some fx) . unK@, the operand @(\ns -> ...) . unK@ is an
-- application, but its lambda checks a case under the givens of @Z@.
-- Thus the result type must fix the types before that lambda.
containsCheckedArgument :: Expr -> Bool
containsCheckedArgument expression
  | checksExpectedResult expression = True
  | otherwise = case expression of
      EInfix lhs _ rhs -> containsCheckedArgument lhs || containsCheckedArgument rhs
      EApp function argument -> containsCheckedArgument function || containsCheckedArgument argument
      EParen inner -> containsCheckedArgument inner
      EPragma _ inner -> containsCheckedArgument inner
      ESourceSpan _ inner -> containsCheckedArgument inner
      ETc _ inner -> containsCheckedArgument inner
      _ -> False

spineResultType :: TcType -> [SpineFrame] -> Maybe TcType
spineResultType ty [] = Just ty
spineResultType ty (frame : rest) = case frame of
  SpineTypeArg {} -> Nothing
  SpineValueArg {} -> resultAfterArgument
  SpineInfixRhs {} -> resultAfterArgument
  _ -> spineResultType ty rest
  where
    resultAfterArgument = case ty of
      TcFunTy _ result -> spineResultType result rest
      _ -> Nothing

-- | Whether a value argument of the spine has a qualified parameter type,
-- as the @a ~ b => OrderingF c d@ of @joinOrderingF@. The planning pass
-- can infer such an argument, as the nested call of @joinOrderingF o1
-- (joinOrderingF o2 EQF)@, under the givens of the parameter. The result
-- type must fix @c@ and @d@ first. If not, the inner @EQF@ makes them
-- equal under the givens, and the outer result then does not hold.
spineHasQualifiedParameter :: TcType -> [SpineFrame] -> Bool
spineHasQualifiedParameter ty frames = case frames of
  [] -> False
  frame : rest -> case frame of
    SpineTypeArg {} -> False
    SpineValueArg {} -> parameter rest
    SpineInfixRhs {} -> parameter rest
    _ -> spineHasQualifiedParameter ty rest
  where
    parameter rest = case ty of
      TcFunTy argument result -> hasQualifiedGivens argument || spineHasQualifiedParameter result rest
      _ -> False

-- | Whether an argument gives its fresh type variables to the quick look of
-- the spine: a bare data constructor, as @Comp@, or an operator section,
-- as @(<$ ctx)@. In @(<$ ctx) <$> case accum of Add w -> ...@ of
-- @fused-effects@, the section fixes the element type of @<$>@ at the
-- type @a@ of the result before the GADT branches are checked. The name
-- of a data constructor starts with an upper-case letter or a colon.
isConstructorArgument :: Expr -> Bool
isConstructorArgument expr =
  case expr of
    EVar name -> case T.uncons (nameText name) of
      Just (first, _) -> isUpper first || first == ':'
      Nothing -> False
    ESectionL {} -> True
    ESectionR {} -> True
    EParen inner -> isConstructorArgument inner
    EPragma _ inner -> isConstructorArgument inner
    ESourceSpan _ inner -> isConstructorArgument inner
    ETc _ inner -> isConstructorArgument inner
    _ -> False

-- | Whether a name is the operator @$@ of the base library. It is in
-- @GHC.Internal.Base@, and a test can declare it in @GHC.Base@.
isDollarOperator :: Name -> Bool
isDollarOperator name =
  case syntaxResolution name of
    Just Resolved {resolutionTarget = EntityGlobal global} ->
      globalNameText global == "$" && globalNameModule global `elem` ["GHC.Base", "GHC.Internal.Base"]
    _ -> False

-- | Whether an argument is an operator section.
isSectionArgument :: Expr -> Bool
isSectionArgument expr =
  case expr of
    ESectionL {} -> True
    ESectionR {} -> True
    EParen inner -> isSectionArgument inner
    EPragma _ inner -> isSectionArgument inner
    ESourceSpan _ inner -> isSectionArgument inner
    ETc _ inner -> isSectionArgument inner
    _ -> False

-- | Whether a type family application is part of a type.
mentionsFamily :: (TyCon -> Bool) -> TcType -> Bool
mentionsFamily family = go
  where
    go ty = case ty of
      TcTyCon tyCon arguments -> family tyCon || any go arguments
      TcFunTy argument result -> go argument || go result
      TcAppTy function argument -> go function || go argument
      TcForAllTy _ body -> go body
      TcQualTy _ body -> go body
      _ -> False

-- | Whether a type has a type family application with an unknown type in
-- its arguments, as @Element t@ with an unsolved @t@. A later unification
-- can make such an application reducible.
mentionsOpenFamily :: (TyCon -> Bool) -> TcType -> Bool
mentionsOpenFamily family = go
  where
    go ty = case ty of
      TcTyCon tyCon arguments
        | family tyCon -> any (not . null . typeMetaVariables) arguments
        | otherwise -> any go arguments
      TcFunTy argument result -> go argument || go result
      TcAppTy function argument -> go function || go argument
      TcForAllTy _ body -> go body
      TcQualTy _ body -> go body
      _ -> False

-- | Whether a polytype is part of a type.
mentionsPolyType :: TcType -> Bool
mentionsPolyType ty = case ty of
  TcForAllTy {} -> True
  TcQualTy {} -> True
  TcFunTy argument result -> mentionsPolyType argument || mentionsPolyType result
  TcAppTy function argument -> mentionsPolyType function || mentionsPolyType argument
  TcTyCon _ arguments -> any mentionsPolyType arguments
  _ -> False

-- | Whether a step is an argument whose expected type has givens.
qualifiedArgument :: SpineStep -> TcM Bool
qualifiedArgument step =
  case step of
    StepArg plan -> hasQualifiedGivens <$> zonkType (argPlanExpected plan)
    _ -> pure False

-- | Whether a type has givens, under its quantifiers.
hasQualifiedGivens :: TcType -> Bool
hasQualifiedGivens ty =
  case ty of
    TcForAllTy _ body -> hasQualifiedGivens body
    TcQualTy (_ : _) _ -> True
    _ -> False

uniqueKey :: Unique -> Int
uniqueKey (Unique key) = key

nameTypeArgs :: Name -> [TcType]
nameTypeArgs name =
  case nameTc name of
    Just pending -> tcOccTypeArgs pending
    Nothing -> []

-- | The first pass over the frames. The remaining type arguments are the
-- instantiation's type arguments that visible type applications have not
-- consumed yet; a value argument ends them. The result holds the
-- instantiation variables of the whole spine.
planSpine :: Maybe TcType -> IntSet -> [TcType] -> TcType -> [SpineFrame] -> TcM ([SpineStep], TcType, IntSet)
planSpine spineExpected = go
  where
    go instantiationVariables _ funTy [] = pure ([], funTy, instantiationVariables)
    go instantiationVariables remainingTypeArgs funTy (frame : frames) =
      case frame of
        SpineAnn ann -> continue (StepAnn ann) instantiationVariables remainingTypeArgs funTy frames
        SpineParen -> continue StepParen instantiationVariables remainingTypeArgs funTy frames
        SpinePragma pragma -> continue (StepPragma pragma) instantiationVariables remainingTypeArgs funTy frames
        SpineTypeArg sp tyArg -> do
          scoped <- getScopedTyVars
          case remainingTypeArgs of
            inferredTy : rest -> do
              expectedKind <- tcTypeKind inferredTy
              explicitTy <- checkSurfaceType scoped tyArg expectedKind
              -- The explicit type may be a polytype. The quick look binds
              -- the instantiation variable to it; the wanted equality
              -- then checks the two agree.
              quickLookUnify instantiationVariables inferredTy explicitTy
              ev <- freshEvVar
              let origin = InstOrigin "visible type application"
                  eqCt =
                    mkWantedEqCt
                      TypeTrace
                        { typeTraceType = inferredTy,
                          typeTraceRole = InferredType,
                          typeTraceOrigin = ConstraintTypeOrigin origin
                        }
                      TypeTrace
                        { typeTraceType = explicitTy,
                          typeTraceRole = RequiredType,
                          typeTraceOrigin = ConstraintTypeOrigin origin
                        }
                      ev
                      origin
                      sp
              continue (StepTypeArg tyArg [eqCt]) instantiationVariables rest funTy frames
            [] -> do
              emitError sp (OtherError "visible type application requires a polymorphic expression")
              continue (StepTypeArg tyArg []) instantiationVariables [] funTy frames
        SpineValueArg sp arg -> valueArg sp arg False instantiationVariables funTy frames
        SpineInfixRhs sp arg -> valueArg sp arg True instantiationVariables funTy frames

    continue step instantiationVariables remainingTypeArgs funTy frames = do
      (steps, resultTy, spineVariables) <- go instantiationVariables remainingTypeArgs funTy frames
      pure (step : steps, resultTy, spineVariables)

    valueArg sp arg isInfixRhs instantiationVariables funTy frames = do
      zonkedFunTy <- zonkType funTy
      -- A function with a polymorphic type, for example a record field
      -- with a higher-rank type, is instantiated at its application. Its
      -- fresh meta-variables are instantiation variables too. This also
      -- applies to the right operand of an infix node, as in
      -- @c `unC` k@ when @unC@ selects a higher-rank field.
      (instantiation, instantiatedFunTy, instantiationVariables') <-
        if isPolyType zonkedFunTy
          then do
            (instantiated, typeArgs, predicates) <- instantiateSigmaType zonkedFunTy
            cts <- mapM (predToCt sp "<application>") predicates
            let pending = pendingAnnotation instantiated typeArgs (map ctEvVar cts) []
                fresh = IntSet.fromList (map uniqueKey (concatMap typeMetaVariables typeArgs))
            pure (Just (pending, cts), instantiated, IntSet.union instantiationVariables fresh)
          else pure (Nothing, zonkedFunTy, instantiationVariables)
      (expectedArgTy, resultTy, arrowCts, arrowCast) <-
        case instantiatedFunTy of
          TcFunTy expectedArgTy resultTy -> pure (expectedArgTy, resultTy, [], Nothing)
          _ -> do
            argTy <- freshMetaTv
            resTy <- freshMetaTv
            let arrowTy = TcFunTy argTy resTy
            quickLookUnify instantiationVariables' instantiatedFunTy arrowTy
            ev <- freshEvVar
            -- A given equality can be what gives the function an arrow
            -- type, and then FC needs the cast the proof carries. The
            -- annotation is dropped again when the proof is reflexivity.
            pure (argTy, resTy, [mkWantedCt (EqPred instantiatedFunTy arrowTy) ev (AppOrigin sp) sp], Just (arrowTy, ev))
      -- An argument of a qualified type is inferred under the givens of
      -- that type. The result type of the spine must fix the types of
      -- the argument type first, as in 'applicationSpine'. With @f $ x@,
      -- the parameter type of @$@ is qualified only after the look at @f@.
      zonkedExpectedArg <- zonkType expectedArgTy
      case (spineExpected, spineResultType resultTy frames) of
        (Just expectedTy, Just spineResult)
          | isGuardedArgument arg,
            hasQualifiedGivens zonkedExpectedArg,
            not (isPolyType expectedTy) ->
              quickLookUnify instantiationVariables' expectedTy spineResult
        _ -> pure ()
      (argState, instantiationVariables'') <-
        if isGuardedArgument arg
          then do
            boundary <- getUniqueBoundary
            -- The expected type only guides an application argument: its
            -- type is still inferred, and the quick look below and the
            -- equality of the second pass relate the two.
            -- The givens of a qualified parameter type are in scope in the
            -- argument. A pattern branch in the argument solves its
            -- wanteds at once, and it can need such a given. In
            -- @withLeqProof p $ withLeqProof q $ case e of Refl -> subNat
            -- m n@, the branch needs the given of @p@. A polytype with a
            -- quantifier gets other skolems in the second pass, thus only
            -- a context without a quantifier is in scope here.
            let argumentGivens = case zonkedExpectedArg of
                  TcQualTy predicates _ -> predicates
                  _ -> []
                -- An argument of a polytype has a level of its own (see
                -- 'checkHigherRankArgument').
                argumentScope = if isPolyType zonkedExpectedArg then pushTcLevel else id
            (arg', argTy, argCts) <- argumentScope (withGivenPredicates argumentGivens (checkExpr expectedArgTy arg))
            -- The instantiation of the argument's own head, as @a@ of
            -- @Oracle :: (forall t. t -> Answer t a) -> Oracle a@ in
            -- @Oracle $ \c -> ...@, gives instantiation variables of this
            -- spine too, as in GHC's quick look. The result type can then
            -- fix them before a later argument is checked under givens.
            -- Only an argument with a polytype in its type needs this. Any
            -- other argument leaves its variables to the solver, which
            -- reduces a type family before it binds one.
            --
            -- A data constructor without a type family application in
            -- either type also gives its variables. In @Comp . (\ns -> case
            -- ns of Z fx -> Some fx)@, the result type then fixes @Comp@ at
            -- @f (g x)@. Thus the branch @Z fx@, checked later under its
            -- givens, does not fix the open @x@ of @Comp@ at the
            -- existential of @Z@.
            --
            -- A bare variable also gives the fresh variables of its
            -- instantiation, as in GHC. In @return $ case args of NotIn ->
            -- Unit; In p -> ...@, the result type then fixes the type of
            -- the case before a GADT branch is checked. Without this, the
            -- first branch fixes it at the type of that branch. Only the
            -- variables of the new instantiation count, thus the type of a
            -- local variable is not changed.
            --
            -- An application with a variable at its head does the same, as
            -- @flip fmap m@ in @flip fmap m $ \x -> case kind of ...@. But
            -- it does not when a type family application in the types has
            -- an unknown argument. A later unification can make that
            -- application reducible, and the solver must reduce it before
            -- it binds a variable.
            --
            -- A variable does not give its variables when the parameter type
            -- is a polytype, as @forall a. c a => f a@ of @bpureC@ in @bpureC
            -- \@(ClassF Monoid f) mempty@. The second pass checks the
            -- variable against that type, under its givens. GHC also does no
            -- quick look at an argument whose type is not a rho type. If the
            -- look bound the type of @mempty@ to the polytype, the given
            -- would not solve @Monoid@.
            zonkedArgTy <- zonkType argTy
            zonkedExpectedArgTy <- zonkType expectedArgTy
            family <- isTypeFamilyTyCon
            let Unique boundaryKey = boundary
                familyFree =
                  isConstructorArgument arg
                    && not (any (mentionsFamily family) (zonkedArgTy : zonkedExpectedArgTy : concat [[left, right] | (left, right) <- sectionEqualities]))
                sectionEqualities = [(left, right) | isSectionArgument arg, ct <- wcSimple argCts, EqPred left right <- [ctPred ct]]
                argumentVariables
                  | mentionsPolyType zonkedArgTy || familyFree || (isVariableApplication arg && not (isPolyType zonkedExpectedArgTy) && (isBareVariable arg || not (any (mentionsOpenFamily family) [zonkedArgTy, zonkedExpectedArgTy]))) =
                      IntSet.fromList
                        [ key
                        | Unique key <- typeMetaVariables zonkedArgTy <> concat [typeMetaVariables left <> typeMetaVariables right | (left, right) <- sectionEqualities],
                          key >= boundaryKey
                        ]
                  | otherwise = IntSet.empty
                extended = IntSet.union instantiationVariables' argumentVariables
            quickLookUnify extended expectedArgTy argTy
            -- An operator section gets its type from equality wanteds, as
            -- @(<$ ctx)@ has the type @t1 -> t2@ with @f t1 ~ t2@. A look
            -- at them gives the structure of that type.
            when familyFree $
              forM_ sectionEqualities (uncurry (quickLookUnify extended))
            pure (ArgInferred boundary arg' argTy argCts, extended)
          else pure (ArgDeferred arg, instantiationVariables')
      let plan =
            ArgPlan
              { argPlanSpan = sp,
                argPlanInstantiation = instantiation,
                argPlanArrowCts = arrowCts,
                argPlanArrowCast = arrowCast,
                argPlanExpected = expectedArgTy,
                argPlanArgument = argState,
                argPlanIsInfixRhs = isInfixRhs
              }
      continue (StepArg plan) instantiationVariables'' [] resultTy frames

-- | The second pass: check each argument and rebuild the nodes.
--
-- An infix node has the operator as its head and the two operands as its
-- first two steps. The rebuild of the node needs the operator and the
-- checked left operand. The walk therefore keeps them from the step of the
-- left operand: the function of that step is the head of the spine, thus it
-- is the operator itself and no annotation hides it. An annotation that the
-- left operand gets is dropped with its application node, because the infix
-- node replaces that node. An infix operator has its own type, which a
-- given never refines, thus the annotation holds no necessary evidence.
checkSpineSteps :: Expr -> [SpineStep] -> TcM (Expr, WantedConstraints)
checkSpineSteps = go Nothing
  where
    go _ fun [] = pure (fun, mempty)
    go operand fun (step : steps) =
      case step of
        StepAnn ann -> go operand (ESourceSpan ann fun) steps
        StepParen -> go operand (EParen fun) steps
        StepPragma pragma -> go operand (EPragma pragma fun) steps
        StepTypeArg tyArg cts -> do
          (expr', moreCts) <- go operand (ETypeApp fun tyArg) steps
          pure (expr', simpleWanteds cts <> moreCts)
        StepArg plan -> do
          let -- The parser gives an infix node no span of its own. An
              -- instantiation of the right operand's function then gets
              -- the span of the operator.
              sp = argPlanSpan plan
              operatorSpan = operand >>= knownSourceSpan . nameSourceSpan . fst
              instantiationSpan = sp <|> (if argPlanIsInfixRhs plan then operatorSpan else Nothing)
              -- A prefix application reads the instantiation of a
              -- variable from an expression annotation, not from the name.
              prefixFun = if argPlanIsInfixRhs plan then prefixOperatorHead fun else fun
              instantiated = maybe prefixFun (\(pending, _) -> instantiateExprAt instantiationSpan pending prefixFun) (argPlanInstantiation plan)
              -- An infix node is rebuilt by matching on the function, so
              -- an annotation there would hide the operator. An infix
              -- operator's type is its own, never refined by a given.
              -- But the application of the operator to its left operand
              -- can have a polymorphic type. The instantiation of that
              -- type needs an annotation, thus the node becomes two
              -- prefix applications.
              rebuildsInfix = argPlanIsInfixRhs plan && isNothing (argPlanInstantiation plan)
              fun' = case argPlanArrowCast plan of
                Just (arrowTy, ev) | not rebuildsInfix -> annotateFunCast arrowTy ev instantiated
                _ -> instantiated
              instantiationCts = maybe [] snd (argPlanInstantiation plan)
          expectedArgTy <- zonkType (argPlanExpected plan)
          -- The equality of the argument stays apart from the constraints
          -- of the argument. An append at each level of a nested application
          -- would copy the constraints of all inner levels one more time.
          (arg', argCts, argEqCts) <-
            if isPolyType expectedArgTy
              then do
                (arg', cts) <- case argPlanArgument plan of
                  ArgDeferred arg -> checkHigherRankArgument sp expectedArgTy arg
                  ArgInferred boundary arg' argTy cts -> pushTcLevel $ checkInferredHigherRankArgument sp boundary expectedArgTy arg' argTy cts
                pure (arg', cts, mempty)
              else do
                (arg', argTy, cts) <-
                  case argPlanArgument plan of
                    ArgDeferred arg -> checkExpr expectedArgTy arg
                    ArgInferred _ arg' argTy cts -> pure (arg', argTy, cts)
                ev <- freshEvVar
                let eqCt = mkWantedCt (EqPred expectedArgTy argTy) ev (AppOrigin sp) sp
                -- A given equality can be what makes the argument fit, and
                -- then FC needs the cast the proof carries. The annotation
                -- is dropped again when the proof is reflexivity.
                pure (annotateExprCast expectedArgTy ev arg', cts, simpleWanted eqCt)
          node <-
            if rebuildsInfix
              then case operand of
                Just (op', lhs') -> pure (EInfix lhs' op' arg')
                Nothing -> abortTc ("infix operator application lost its operator node at " <> show sp)
              else pure (EApp fun' arg')
          let operand' = case fun of
                EVar op' -> Just (op', arg')
                _ -> Nothing
          (expr', moreCts) <- go operand' node steps
          pure (expr', simpleWanteds (instantiationCts <> argPlanArrowCts plan) <> argCts <> argEqCts <> moreCts)

-- | Give the operator at the head of an application the form of a prefix
-- variable. The instantiation annotation of the operator name moves to an
-- expression annotation on the variable.
prefixOperatorHead :: Expr -> Expr
prefixOperatorHead expr =
  case expr of
    EApp fun arg -> EApp (prefixOperatorHead fun) arg
    ESourceSpan ann inner -> ESourceSpan ann (prefixOperatorHead inner)
    ETc ann inner -> ETc ann (prefixOperatorHead inner)
    EVar name ->
      case nameTc name of
        Just _ -> atSpan (knownSourceSpan (nameSourceSpan name)) expr
        Nothing -> expr
    _ -> expr

-- | Check an argument against a polytype. The argument is inferred and
-- its type unified with the skolemized polytype.
--
-- An expression that takes the expected type (a @do@ block, a @case@)
-- is checked against the skolemized body instead: the result type of a
-- @do@ block that the polytype fixes must reach its statements, or a
-- type family application over the monad is stuck while they are
-- checked and a meta variable is solved the wrong way.
--
-- The argument is the scope of the skolems of the polytype, thus it has a
-- level of its own. A meta variable of the enclosing scope then waits for
-- a type family application that holds a meta variable of the argument
-- (see 'Aihc.Tc.Solve.Family.waitsForReduction').
checkHigherRankArgument :: Maybe SourceSpan -> TcType -> Expr -> TcM (Expr, WantedConstraints)
checkHigherRankArgument sp expectedTy arg = pushTcLevel (checkArgumentInScope sp expectedTy arg)

checkArgumentInScope :: Maybe SourceSpan -> TcType -> Expr -> TcM (Expr, WantedConstraints)
checkArgumentInScope sp expectedTy arg
  | checksExpectedResult arg = do
      boundary <- getUniqueBoundary
      skolemized@(skolems, predicates, expectedBody) <- skolemizeSigmaType expectedTy
      -- A lambda can bind the type variables of the polytype. Its
      -- parameters for types go away, and each gives its name to a skolem.
      (valueArg, typeNames) <- lambdaTypeParameters sp (zip (sigmaTypeBinders expectedTy) skolems) arg
      let inTypeScope
            | null typeNames = id
            | otherwise = withImpliedScopedTyVars (Map.fromList [(name, (skolem, tvKind skolem)) | (name, skolem) <- typeNames])
      givesEquality <- contextGivesEquality predicates
      (arg', actualTy, argCts) <- givenEqualityArgumentScope givesEquality (withGivenPredicates predicates (inTypeScope (checkExpr expectedBody valueArg)))
      finishHigherRankArgument sp boundary expectedTy skolemized arg' actualTy argCts
  | otherwise = do
      boundary <- getUniqueBoundary
      -- The argument is in the scope of the givens of the polytype. Thus
      -- its own meta variables get the level of that scope.
      givesEquality <- contextGivesEquality (sigmaTypeContext expectedTy)
      (arg', actualTy, argCts) <- givenEqualityArgumentScope givesEquality (inferExpr arg)
      checkInferredHigherRankArgument sp boundary expectedTy arg' actualTy argCts

-- | The binders of the quantifiers at the front of a polytype, in the
-- order in which 'skolemizeSigmaType' opens them.
sigmaTypeBinders :: TcType -> [TyVarId]
sigmaTypeBinders ty =
  case ty of
    TcForAllTy binder body -> binder : sigmaTypeBinders body
    TcQualTy _ body -> sigmaTypeBinders body
    _ -> []

-- | Remove the parameters for types from a lambda that is checked against
-- a polytype. The second argument has each binder at the front of the
-- polytype with its skolem. The result has the lambda without these
-- parameters, and the name of each parameter with its skolem.
--
-- The binder of a visible @forall@ takes one parameter, which is a
-- variable or a wildcard: in @\t x -> (x :: t)@ for @forall a -> a -> a@,
-- the name @t@ is the type variable @a@. The binder of an invisible
-- @forall@ takes a type abstraction, if the lambda has one at that
-- position: in @\ \@c y -> (y :: c)@ for @forall c. c -> c@, the name
-- @c@ is the type variable. The abstraction @\@_@ gives no name.
--
-- An expression that is not a lambda stays as it is.
lambdaTypeParameters :: Maybe SourceSpan -> [(TyVarId, TyVarId)] -> Expr -> TcM (Expr, [(Text, TyVarId)])
lambdaTypeParameters sp binders expression =
  case expression of
    ESourceSpan ann inner -> inside (ESourceSpan ann) inner
    EParen inner -> inside EParen inner
    ELambdaPats annotation patterns body
      | needsTypeParameters patterns -> do
          (patterns', names) <- consume binders patterns
          pure (if null patterns' then body else ELambdaPats annotation patterns' body, names)
    _ -> pure (expression, [])
  where
    inside wrap inner = do
      (inner', names) <- lambdaTypeParameters sp binders inner
      pure (wrap inner', names)
    needsTypeParameters patterns =
      any (tvVisible . fst) binders || any (isJust . abstractionOf) patterns
    consume [] patterns = pure (patterns, [])
    consume _ [] = pure ([], [])
    consume ((binder, skolem) : rest) patterns@(pattern' : later)
      | tvVisible binder =
          case parameterName pattern' of
            Just name -> named name skolem <$> consume rest later
            Nothing -> do
              emitError sp (OtherError "unsupported: the parameter of a lambda for a required type argument can only be a variable or a wildcard")
              consume rest later
      | Just abstraction <- abstractionOf pattern' = do
          when (isJust (tyVarBinderKind abstraction)) $
            emitError sp (OtherError "unsupported: a type abstraction of a lambda has a kind signature")
          named (tyVarBinderName abstraction) skolem <$> consume rest later
      | otherwise = consume rest patterns
    named name skolem (patterns, names) = (patterns, [(name, skolem) | name /= "_"] <> names)
    abstractionOf pattern' =
      case pattern' of
        PSourceSpan _ inner -> abstractionOf inner
        PTypeBinder binder -> Just binder
        _ -> Nothing
    -- The name of a variable pattern or a wildcard.
    parameterName pattern' =
      case pattern' of
        PSourceSpan _ inner -> parameterName inner
        PParen inner -> parameterName inner
        PWildcard -> Just "_"
        PVar name -> Just (unqualifiedNameText name)
        _ -> Nothing

-- | The context of a polytype, below its quantifiers.
sigmaTypeContext :: TcType -> [Pred]
sigmaTypeContext ty =
  case ty of
    TcForAllTy _ body -> sigmaTypeContext body
    TcQualTy predicates body -> predicates <> sigmaTypeContext body
    _ -> []

-- | The scope of an argument that is checked against a polytype. When the
-- context of the polytype gives an equality, the argument is an
-- implication with a given equality, as in GHC. Then the scope has a new
-- level, and each meta variable of the enclosing scope is untouchable in
-- it (see 'isUntouchableMeta'). The given can prove an equality that
-- mentions such a meta variable, thus only the enclosing scope can fix it.
-- In @withRefl t x :: r@ with @withRefl :: T w v -> (w ~ v => r) -> r@ and
-- @x :: v@, the argument must not fix @r := v@. The enclosing scope can
-- fix @r := w@, and the given then proves @v ~ w@.
givenEqualityArgumentScope :: Bool -> TcM a -> TcM a
givenEqualityArgumentScope givesEquality
  | givesEquality = pushTcLevel . withGivenEqualityScope
  | otherwise = id

-- | Whether a context gives an equality. An equality of a type with
-- itself gives no equality.
contextGivesEquality :: [Pred] -> TcM Bool
contextGivesEquality predicates = any givesEquality <$> mapM zonkPred predicates
  where
    givesEquality predicate =
      case predicate of
        EqPred left right -> left /= right
        _ -> False

-- | Whether a given is an equality. Only an equality can prove that two
-- types that do not unify are equal.
isEqualityGiven :: Pred -> Bool
isEqualityGiven predicate =
  case predicate of
    EqPred {} -> True
    _ -> False

-- | Check an already inferred argument against a polytype. The boundary
-- was taken before the inference: a meta-variable older than it must not
-- mention the skolems.
--
-- The inferred type can be more polymorphic than the body of the
-- polytype. 'subsumeToExpected' then changes the argument to that body.
-- With the field @label :: forall t. L t@ of a record @B s@ and the
-- constructor @Map :: (forall s. v s -> w s) -> Map v w@, the argument of
-- @Map label@ becomes @\x -> label x \@s@.
checkInferredHigherRankArgument :: Maybe SourceSpan -> Unique -> TcType -> Expr -> TcType -> WantedConstraints -> TcM (Expr, WantedConstraints)
checkInferredHigherRankArgument sp boundary expectedTy arg' actualTy argCts = do
  skolemized@(_, _, expectedBody) <- skolemizeSigmaType expectedTy
  (arg'', actualTy', argCts') <- subsumeToExpected sp expectedBody (arg', actualTy, argCts)
  finishHigherRankArgument sp boundary expectedTy skolemized arg'' actualTy' argCts'

-- | Tie an argument of a higher-rank application to the skolemized
-- polytype it was checked or inferred against.
finishHigherRankArgument :: Maybe SourceSpan -> Unique -> TcType -> ([TyVarId], [Pred], TcType) -> Expr -> TcType -> WantedConstraints -> TcM (Expr, WantedConstraints)
finishHigherRankArgument sp boundary expectedTy (skolems, predicates, expectedBody) arg' actualTy argCts = do
  -- An equality that a stuck type family application leaves undecided
  -- becomes a wanted: the meta variable that blocks the reduction may
  -- only be solved by a later part of the enclosing binding.
  --
  -- A given of the enclosing scope can also be necessary. In @instance
  -- (pty ~ Basic) => Mask (Program pty n)@, the argument @f :: forall b.
  -- Program Basic n b -> ...@ of @mb :: (forall a. Program pty n a -> ...)
  -- -> ...@ needs the given @pty ~ Basic@.
  outerGivens <- getGivenPredicates
  -- A local given can still be an unknown constraint, as the @c@ of
  -- @(\\) :: HasDict c e => (c => r) -> e -> r@ is until the functional
  -- dependency of @HasDict@ fixes it. Its equalities can then rewrite the
  -- type of the argument: with the given @Sel r ~ f@, the result @Sel r@
  -- is @f@. When the expected type still holds a meta variable, as the
  -- type of a @case@ scrutinee does, a unification now would fix it without
  -- the givens. Thus the argument and all its wanteds wait for the given.
  unknownGivenTypes <- any isUnknownConstraint <$> mapM zonkPred predicates
  unknownGivens <-
    if unknownGivenTypes
      then typeMentionsMeta <$> zonkType expectedBody
      else pure False
  let underGivens = not (null predicates) || any isEqualityGiven outerGivens
  givesEquality <- contextGivesEquality predicates
  -- An argument can be inferred before its expected type is known. Its
  -- own meta variables are not older than the boundary, and they belong
  -- to the scope of the argument. Thus they get the level of that scope
  -- and stay touchable in it.
  when givesEquality $ do
    ownTy <- zonkType (TcQualTy (map ctPred (wcSimple argCts)) actualTy)
    let Unique boundaryKey = boundary
        own = [meta | meta@(Unique key) <- typeMetaVariables ownTy, key >= boundaryKey]
    givenEqualityArgumentScope True (adoptMetaLevels own)
  deferred <-
    if unknownGivens
      then pure [(actualTy, expectedBody)]
      else
        if underGivens
          then givenEqualityArgumentScope givesEquality (unifyDeferringUnderGivens sp actualTy expectedBody)
          else unifyDeferring sp (AppOrigin sp) actualTy expectedBody
  -- Under givens, a deferred equality can need them, as @StM m a ~ a@
  -- needs the given @Pure m a@. Then the argument gets a cast to the
  -- expected type, and the proof of the cast can use the givens.
  (castArg, deferredCts) <-
    if not underGivens || null deferred
      then (arg',) <$> mapM deferredConstraint deferred
      else do
        evidence <- freshEvVar
        pure (annotateExprCast expectedBody evidence arg', [mkWantedCt (EqPred expectedBody actualTy) evidence (AppOrigin sp) sp])
  reduceEscapingFamilySolutions boundary skolems (TcFunTy actualTy expectedBody)
  rejectEscapingHigherRankMetas sp boundary skolems actualTy
  givenCts <- mapM makeGiven predicates
  let (equalityCts, dictionaryCts) =
        if unknownGivens
          then ([], wcSimple argCts <> deferredCts)
          else partition isEqualityConstraint (wcSimple argCts <> deferredCts)
  residualEqualities <- givenEqualityArgumentScope givesEquality (concat <$> mapM (solveEqualityConstraint predicates) equalityCts)
  -- A functional dependency of a local given can fix a meta variable of
  -- the given: in @coerce (Magic k)@ of the reflection trick, the given
  -- @Reifies Skolem a0@ of the field of @Magic@ and the wanted @Reifies
  -- Skolem a@ of @k@ give @a0 := a@ by the dependency @s -> a@.
  _ <- improveFunDeps predicates dictionaryCts
  -- The improvement can give a meta variable of the enclosing scope a type
  -- with a skolem of the polytype: the given @Reifies Skolem a0@ and the
  -- wanted @Reifies Skolem (Proxy s)@ give @a0 := Proxy s@. The skolem
  -- then escapes, as GHC reports. Thus the escape check runs again, also
  -- over the givens, where such a meta variable can be.
  rejectEscapingHigherRankMetas sp boundary skolems (TcQualTy predicates actualTy)
  residualDictionaries <-
    if unknownGivens
      then pure dictionaryCts
      else concat <$> mapM (solveDictionary predicates) dictionaryCts
  -- A wanted that the local givens do not solve can need them and the
  -- givens of the enclosing scope together, as an instance context does.
  -- A given can also wait on a meta variable that a later argument
  -- solves, as the @c@ of @(c => r) -> e -> r@ waits on @e@. The wanted
  -- leaves with the local givens, as a wanted that leaves a pattern
  -- branch does.
  let withArgumentGivens ct = ct {ctBranchGivens = givenCts <> ctBranchGivens ct}
      annotatedArg = atSpan sp (ETc (ExprAbs (fromTcAnnotation (pendingTypeLambdaAnnotation expectedTy skolems (map ctEvVar givenCts)))) castArg)
  -- The implications of the argument are under the local givens too. The
  -- implication has no skolems: the check of the argument type reports an
  -- escape of its skolems, and the escape message of an implication is
  -- about a pattern.
  level <- getTcLevel
  let underArgument
        | null (wcImplications argCts) = []
        | otherwise =
            [ Implication
                { implLevel = level,
                  implSkolems = [],
                  implGivens = givenCts,
                  implWanted = mempty {wcImplications = wcImplications argCts},
                  implStatus = Unsolved,
                  implSpan = sp
                }
            ]
  pure (annotatedArg, WantedConstraints {wcSimple = map withArgumentGivens (residualEqualities <> residualDictionaries), wcImplications = underArgument})
  where
    deferredConstraint (left, right) = do
      evidence <- freshEvVar
      pure (mkWantedCt (EqPred left right) evidence (AppOrigin sp) sp)

    makeGiven predicate = do
      evidence <- freshEvVar
      bindEvidence evidence (EvGiven predicate)
      pure ((mkWantedCt predicate evidence (AppOrigin sp) sp) {ctFlavor = Given})

    isEqualityConstraint ct =
      case ctPred ct of
        EqPred {} -> True
        _ -> False

    solveEqualityConstraint givens ct = do
      result <- withGivenPredicates givens (solveEquality ct)
      pure $ case result of
        EqSolved -> []
        EqStuck stuck -> [stuck]
        EqError _ -> [ct]

    solveDictionary = solveDictionaryWithin (20 :: Int)

    solveDictionaryWithin fuel givens ct = do
      result <- solveDictWithGivens givens ct
      case result of
        DictSolved -> pure []
        DictStuck stuck -> reduceEscapingDictionary fuel givens stuck

    -- A stuck wanted that mentions a skolem of the polytype cannot leave
    -- the argument. When one instance matches it, that instance reduces
    -- it, and only the context of the instance can leave.
    reduceEscapingDictionary fuel givens stuck = do
      overflowed <- depthLimitReached
      predicate <- zonkPred (ctPred stuck)
      if fuel > 0 && not overflowed && any (`predMentionsTyVar` predicate) skolems
        then do
          reduced <- reduceByInstance WaitForGivens givens stuck
          case reduced of
            Just parts -> concat <$> mapM (solveDictionaryWithin (fuel - 1) givens) parts
            Nothing -> pure [stuck]
        else pure [stuck]

    predMentionsTyVar tyVar predicate =
      case predicate of
        ClassPredApp _ classKindArguments args -> any (typeMentionsTyVar tyVar) (classKindArguments <> args)
        _ -> False

instantiateSigmaType :: TcType -> TcM (TcType, [TcType], [Pred])
instantiateSigmaType = go []
  where
    go arguments (TcForAllTy binder body) = do
      argument <- freshMetaTvOfKind (tvKind binder)
      go (arguments <> [argument]) (applySubst (Map.singleton (tvUnique binder) argument) body)
    -- Consecutive contexts are one context: @Pro p => Str p => t@, which a
    -- synonym such as @type Optic_ k p = Constraints k p => ...@ gives
    -- under another context, is @(Pro p, Str p) => t@. The dictionaries
    -- are arguments in the same order in both forms.
    go arguments (TcQualTy predicates body) = pure (inner, arguments, predicates <> nested)
      where
        (nested, inner) = consecutiveContexts body
    go arguments ty = pure (ty, arguments, [])
    consecutiveContexts (TcQualTy predicates body) =
      let (nested, inner) = consecutiveContexts body in (predicates <> nested, inner)
    consecutiveContexts ty = ([], ty)

-- | Replace the quantified variables of a polytype with skolems. The
-- skolems are in scope only in the expression that has this type. Thus the
-- caller must run this function one level below the enclosing scope. Then an
-- enclosing binding group does not abstract over a constraint that mentions
-- the skolems (see 'Aihc.Tc.Solve.partitionTrappedCts'). An argument of a
-- polytype already has this level (see 'checkHigherRankArgument').
skolemizeSigmaType :: TcType -> TcM ([TyVarId], [Pred], TcType)
skolemizeSigmaType = go [] []
  where
    go skolems predicates (TcForAllTy binder body) = do
      skolem <- setTyVarKind (tvKind binder) <$> freshSkolemTv (tvName binder)
      go (skolems <> [skolem]) predicates (applySubst (Map.singleton (tvUnique binder) (TcTyVar skolem)) body)
    go skolems predicates (TcQualTy morePredicates body) = do
      -- The given @IP "x" a@ of @bindIP \@"x"@ is the implicit parameter
      -- @?x :: a@, so it binds @?x@ in the argument.
      givens <- mapM zonkImplicitParamPred morePredicates
      go skolems (predicates <> givens) body
    go skolems predicates ty = pure (skolems, predicates, ty)

rejectEscapingHigherRankMetas :: Maybe SourceSpan -> Unique -> [TyVarId] -> TcType -> TcM ()
rejectEscapingHigherRankMetas sp (Unique boundaryInt) skolems actualTy = do
  let olderMetas = filter (isOlderThan boundaryInt) (typeMetaVariables actualTy)
  escaped <- anyM (metaMentionsAnySkolem skolems) olderMetas
  when escaped $
    emitError sp (OtherError "higher-rank type variable escapes its argument")
  where
    isOlderThan threshold (Unique metaInt) = metaInt < threshold

-- | Reduce the type families in the solution of an older meta variable
-- when the solution mentions a skolem of the polytype.
--
-- The unification can give an older meta variable a type family
-- application with a skolem. In @pure (D anyToken)@ with @data D s r = D
-- (forall g. P g s r)@, the meta variable @r0@ gets @ParserInput (P g
-- s0)@. The equation @ParserInput (P g s) = s@ reduces it to @s0@, so the
-- skolem @g@ does not escape. Without the reduction, the type of the
-- enclosing expression mentions @g@ outside its binder.
reduceEscapingFamilySolutions :: Unique -> [TyVarId] -> TcType -> TcM ()
reduceEscapingFamilySolutions (Unique boundaryInt) skolems ty =
  mapM_ reduceSolution (filter isOlder (typeMetaVariables ty))
  where
    isOlder (Unique metaInt) = metaInt < boundaryInt
    mentionsSkolem solution = any (`typeMentionsTyVar` solution) skolems
    reduceSolution meta = do
      solution <- zonkType (TcMetaTv meta)
      case solution of
        TcMetaTv {} -> pure ()
        _
          | mentionsSkolem solution -> do
              reduced <- reduceTypeFamilies solution
              if mentionsSkolem reduced || reduced == solution
                then pure ()
                else writeMetaTv meta reduced
          | otherwise -> pure ()

metaMentionsAnySkolem :: [TyVarId] -> Unique -> TcM Bool
metaMentionsAnySkolem skolems meta = do
  ty <- zonkType (TcMetaTv meta)
  pure (any (`typeMentionsTyVar` ty) skolems)

anyM :: (a -> TcM Bool) -> [a] -> TcM Bool
anyM _ [] = pure False
anyM predicate (value : values) = do
  matches <- predicate value
  if matches then pure True else anyM predicate values

typeMetaVariables :: TcType -> [Unique]
typeMetaVariables ty =
  case ty of
    TcTyVar {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcMetaTv meta -> [meta]
    TcKindedTyCon _ kindArguments -> concatMap typeMetaVariables kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap typeMetaVariables kindArguments <> concatMap typeMetaVariables arguments
    TcFunTy argument result -> typeMetaVariables argument <> typeMetaVariables result
    TcForAllTy _ body -> typeMetaVariables body
    TcQualTy predicates body -> concatMap predicateMetaVariables predicates <> typeMetaVariables body
    TcAppTy function argument -> typeMetaVariables function <> typeMetaVariables argument

predicateMetaVariables :: Pred -> [Unique]
predicateMetaVariables predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> concatMap typeMetaVariables (classKindArguments <> arguments)
    EqPred left right -> typeMetaVariables left <> typeMetaVariables right
    IParamPred _ payload -> typeMetaVariables payload
    IrredPred constraint -> typeMetaVariables constraint
    QuantifiedPred variables antecedents consequent ->
      concatMap (typeMetaVariables . tvKind) variables
        <> concatMap predicateMetaVariables antecedents
        <> predicateMetaVariables consequent

isTypeArgFrame :: SpineFrame -> Bool
isTypeArgFrame frame = case frame of
  SpineTypeArg {} -> True
  _ -> False

-- | The type arguments that the visible type applications of a spine head
-- instantiate, in order. For most heads these are the arguments of the
-- specified binders ('pendingTypeArgs'). A GADT constructor can have
-- other visible binders (see 'Aihc.Tc.Env.dciVisibleTyVars').
visibleTypeArgs :: Expr -> TcM [TcType]
visibleTypeArgs expr =
  case occurrenceName expr of
    Just (name, pending) -> do
      let typeArgs = tcOccTypeArgs pending
          defaultArgs = drop (tcOccInferredTypeArgs pending) typeArgs
      target <- resolvedTermTarget name
      binder <- lookupResolvedTerm (nameToText name) target
      case binder of
        Just (TcIdBinder (ForAll tyVars _ body) _)
          | length tyVars == length typeArgs -> do
              visible <- constructorVisibleTyVars target body
              let argumentOf = Map.fromList (zip (map tvUnique tyVars) typeArgs)
              pure $ case visible of
                Just visibleTyVars -> mapMaybe ((`Map.lookup` argumentOf) . tvUnique) visibleTyVars
                Nothing -> defaultArgs
        _ -> pure defaultArgs
    Nothing -> pure (pendingTypeArgs expr)
  where
    occurrenceName current = case current of
      ESourceSpan _ inner -> occurrenceName inner
      ETc (ExprCast _) inner -> occurrenceName inner
      EVar name -> (name,) <$> nameTc name
      EParen inner -> occurrenceName inner
      EPragma _ inner -> occurrenceName inner
      _ -> Nothing

pendingTypeArgs :: Expr -> [TcType]
pendingTypeArgs = occurrenceTypeArgs (\pending -> drop (tcOccInferredTypeArgs pending) (tcOccTypeArgs pending))

-- | All the type arguments of the instantiation of an expression, with the
-- inferred arguments.
instantiatedTypeArgs :: Expr -> [TcType]
instantiatedTypeArgs = occurrenceTypeArgs tcOccTypeArgs

occurrenceTypeArgs :: (TcOccurrence -> [TcType]) -> Expr -> [TcType]
occurrenceTypeArgs select = go
  where
    go expr =
      case expr of
        ESourceSpan _ inner -> go inner
        ETc info inner ->
          case info of
            ExprInst pending -> select pending
            ExprAbs _ -> []
            ExprWrap _ -> []
            ExprCast _ -> go inner
        -- The name of a variable holds the annotation of the occurrence.
        EVar name -> maybe [] select (nameTc name)
        ETypeApp fun _ -> go fun
        EParen inner -> go inner
        EPragma _ inner -> go inner
        _ -> []

-- | Without PostfixOperators, the left section @(e op)@ is the function
-- @\\y -> op e y@. Its annotation records the type of @y@.
--
-- With PostfixOperators, the left section is the application @op e@. Its
-- annotation records no argument type, so the desugarer applies @op@ to
-- @e@ only.
inferSectionL :: Maybe SourceSpan -> Expr -> Name -> TcM (Expr, TcType, WantedConstraints)
inferSectionL sp inner op = do
  postfix <- tcPostfixOperators
  if postfix then inferPostfixSection sp inner op else inferBinarySectionL sp inner op

-- The operand of a left section is one value argument of the operator
-- (see 'ctNestedDepth').
inferPostfixSection :: Maybe SourceSpan -> Expr -> Name -> TcM (Expr, TcType, WantedConstraints)
inferPostfixSection sp inner op = do
  (op', opTy, opCts) <- inferOperator sp op
  (inner', innerTy, innerCts) <- inferExpr inner
  resultTy <- freshMetaTv
  evidence <- freshEvVar
  let operatorTy = TcFunTy innerTy resultTy
      pending = pendingAnnotation resultTy [] [] []
      wanted = mkWantedCt (EqPred opTy operatorTy) evidence (AppOrigin sp) sp
      op'' = annotateOperatorCast operatorTy evidence op'
  pure (atSpan sp (ESectionL (Just (fromTcAnnotation pending)) inner' op''), resultTy, applyValueArguments 1 (simpleWanteds opCts) <> innerCts <> simpleWanted wanted)

-- | A section operand of a polymorphic parameter type, such as a lens
-- in @(.^ l)@, is checked against that polytype like an application
-- argument. Inference would instantiate the operand.
--
-- The left-out operand can also have a polymorphic parameter type, as
-- the lens in @(f \`over\`)@. Then the section type keeps that polytype
-- as its parameter type. GHC gives the same type with Quick Look. A meta
-- variable cannot stand for a polytype, thus the operator type must give
-- the section type.
inferBinarySectionL :: Maybe SourceSpan -> Expr -> Name -> TcM (Expr, TcType, WantedConstraints)
inferBinarySectionL sp inner op = do
  (op', opTy, opCts) <- inferOperator sp op
  zonkedOpTy <- zonkType opTy
  case zonkedOpTy of
    TcFunTy innerExpected sectionTy@(TcFunTy argumentTy _)
      | isPolyType innerExpected || isPolyType argumentTy -> do
          (inner', innerCts) <- checkHigherRankArgument sp innerExpected inner
          let pending = pendingAnnotation sectionTy [] [] [argumentTy]
          pure (atSpan sp (ESectionL (Just (fromTcAnnotation pending)) inner' op'), sectionTy, applyValueArguments 1 (simpleWanteds opCts) <> innerCts)
    _ -> do
      (inner', innerTy, innerCts) <- case zonkedOpTy of
        TcFunTy innerExpected _ -> inferSectionOperand innerExpected inner
        _ -> inferExpr inner
      argumentTy <- freshMetaTv
      resultTy <- freshMetaTv
      evidence <- freshEvVar
      let sectionTy = TcFunTy argumentTy resultTy
          operatorTy = TcFunTy innerTy sectionTy
          pending = pendingAnnotation sectionTy [] [] [argumentTy]
          wanted = mkWantedCt (EqPred opTy operatorTy) evidence (AppOrigin sp) sp
          op'' = annotateOperatorCast operatorTy evidence op'
      pure (atSpan sp (ESectionL (Just (fromTcAnnotation pending)) inner' op''), sectionTy, applyValueArguments 1 (simpleWanteds opCts) <> innerCts <> simpleWanted wanted)

-- | A right section. Each operand of a polymorphic parameter type is
-- handled as in 'inferBinarySectionL'.
--
-- The section is a function of the left operand, thus each wanted of the
-- operator gets the nested depth zero (see 'ctNestedDepth').
inferSectionR :: Maybe SourceSpan -> Name -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferSectionR sp op inner = do
  (op', opTy, opCts) <- inferOperator sp op
  zonkedOpTy <- zonkType opTy
  case zonkedOpTy of
    TcFunTy argumentTy (TcFunTy innerExpected resultTy)
      | isPolyType innerExpected || isPolyType argumentTy -> do
          (inner', innerCts) <- checkHigherRankArgument sp innerExpected inner
          let sectionTy = TcFunTy argumentTy resultTy
              pending = pendingAnnotation sectionTy [] [] [argumentTy]
          pure (atSpan sp (ESectionR (Just (fromTcAnnotation pending)) op' inner'), sectionTy, applyValueArguments maxBound (simpleWanteds opCts) <> innerCts)
    _ -> do
      (inner', innerTy, innerCts) <- case zonkedOpTy of
        TcFunTy _ (TcFunTy innerExpected _) -> inferSectionOperand innerExpected inner
        _ -> inferExpr inner
      argumentTy <- freshMetaTv
      resultTy <- freshMetaTv
      evidence <- freshEvVar
      let sectionTy = TcFunTy argumentTy resultTy
          operatorTy = TcFunTy argumentTy (TcFunTy innerTy resultTy)
          pending = pendingAnnotation sectionTy [] [] [argumentTy]
          wanted = mkWantedCt (EqPred opTy operatorTy) evidence (AppOrigin sp) sp
          op'' = annotateOperatorCast operatorTy evidence op'
      pure (atSpan sp (ESectionR (Just (fromTcAnnotation pending)) op'' inner'), sectionTy, applyValueArguments maxBound (simpleWanteds opCts) <> innerCts <> simpleWanted wanted)

-- | Infer a section operand. An operand that uses an expected type gets the
-- parameter type of the operator, as an application argument does. In @((\(x
-- :& _) -> x) .)@, the match on a GADT constructor gives an equality for the
-- type of @x@. The result type of the lambda must then come from the operator,
-- because a type variable of the match cannot leave the match.
inferSectionOperand :: TcType -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferSectionOperand expected inner
  | checksExpectedResult inner = checkExpr expected inner
  | otherwise = inferExpr inner

inferIf :: Maybe SourceSpan -> Maybe Name -> Expr -> Expr -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferIf sp method cond thenE elseE = do
  (cond', condTy, condCts) <- inferExpr cond
  (thenE', thenTy, thenCts) <- inferExpr thenE
  (elseE', elseTy, elseCts) <- inferExpr elseE
  resultTy <- freshMetaTv
  condEv <- freshEvVar
  expectedBoolTy <- boolType
  let condCt = mkWantedCt (EqPred condTy expectedBoolTy) condEv (AppOrigin sp) sp
  thenEv <- freshEvVar
  elseEv <- freshEvVar
  let thenCt = mkWantedCt (EqPred thenTy resultTy) thenEv (AppOrigin sp) sp
      elseCt = mkWantedCt (EqPred elseTy resultTy) elseEv (AppOrigin sp) sp
      cond'' = annotateBranchCast expectedBoolTy condEv cond'
      thenE'' = annotateBranchCast resultTy thenEv thenE'
      elseE'' = annotateBranchCast resultTy elseEv elseE'
  pure (atSpan sp (EIf (Just resultTy) method cond'' thenE'' elseE''), resultTy, condCts <> thenCts <> elseCts <> simpleWanteds [condCt, thenCt, elseCt])

-- | A multi-way if is a guarded right-hand side without a binding. Each
-- alternative has the result type.
inferMultiWayIf :: Maybe SourceSpan -> [GuardedRhs Expr] -> TcM (Expr, TcType, WantedConstraints)
inferMultiWayIf sp alternatives = do
  (alternatives', resultTy, cts) <- inferGuardedRhss inferExpr alternatives
  pure (atSpan sp (EMultiWayIf (Just resultTy) alternatives'), resultTy, cts)

-- | RebindableSyntax gives an if expression the in-scope ifThenElse.
--
-- The method name gets the method annotation and the cast onto the type
-- that the if expression uses. The expression gets the result annotation.
-- The desugarer applies the method to the condition and the two branches.
inferRebindableIf :: Maybe SourceSpan -> Name -> Resolved -> Expr -> Expr -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferRebindableIf sp method resolution cond thenE elseE = do
  (cond', condTy, condCts) <- inferExpr cond
  (thenE', thenTy, thenCts) <- inferExpr thenE
  (elseE', elseTy, elseCts) <- inferExpr elseE
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp "ifThenElse" resolution
  resultTy <- freshMetaTv
  equalityEvidence <- freshEvVar
  let expectedMethodTy = TcFunTy condTy (TcFunTy thenTy (TcFunTy elseTy resultTy))
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) equalityEvidence (OccurrenceOf "ifThenElse") sp
      methodPending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure
    ( atSpan sp (EIf (Just resultTy) (Just (annotateSyntaxMethodName expectedMethodTy equalityEvidence methodPending method)) cond' thenE' elseE'),
      resultTy,
      condCts <> thenCts <> elseCts <> simpleWanteds (methodCts <> [methodEquality])
    )

-- | Negation applies the resolved negate method to its operand.
--
-- The method name gets the method annotation and the cast onto the type
-- that the negation uses. The expression gets the result annotation. The
-- desugarer applies the method to the operand.
inferNegate :: Maybe SourceSpan -> Name -> Resolved -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferNegate sp method resolution inner = do
  (inner', innerTy, innerCts) <- inferExpr inner
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp "negate" resolution
  resultTy <- freshMetaTv
  equalityEvidence <- freshEvVar
  let expectedMethodTy = TcFunTy innerTy resultTy
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) equalityEvidence (OccurrenceOf "negate") sp
      methodPending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure
    ( atSpan sp (ENegate (Just resultTy) (annotateSyntaxMethodName expectedMethodTy equalityEvidence methodPending method) inner'),
      resultTy,
      innerCts <> simpleWanteds (methodCts <> [methodEquality])
    )

-- | A static form applies the resolved staticForm syntax term to the site
-- of the form and to the operand. The type of staticForm is
-- @(IsStatic p, Typeable a) => Addr# -> a -> p a@. Thus the static form has
-- the type @p a@ for the operand type @a@, as GHC gives it.
--
-- The method name gets the method annotation and the cast onto the type
-- that the static form uses. The expression gets the result annotation.
-- The desugarer gives the site as a string literal.
inferStatic :: Maybe SourceSpan -> Name -> Resolved -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferStatic sp method resolution inner = do
  (inner', innerTy, innerCts) <- inferExpr inner
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp "staticForm" resolution
  siteTy <- freshMetaTv
  resultTy <- freshMetaTv
  equalityEvidence <- freshEvVar
  let expectedMethodTy = TcFunTy siteTy (TcFunTy innerTy resultTy)
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) equalityEvidence (OccurrenceOf "staticForm") sp
      methodPending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure
    ( atSpan sp (EStatic (Just resultTy) (annotateSyntaxMethodName expectedMethodTy equalityEvidence methodPending method) inner'),
      resultTy,
      innerCts <> simpleWanteds (methodCts <> [methodEquality])
    )

-- | Record dot syntax applies the getField syntax term at the label of the
-- field, as GHC does. The expression @e.x@ is @getField \@"x" e@.
inferGetField :: Maybe SourceSpan -> Name -> Resolved -> Expr -> Name -> TcM (Expr, TcType, WantedConstraints)
inferGetField sp method resolution record field = do
  (record', recordTy, recordCts) <- inferExpr record
  (field', resultTy, fieldCts) <- inferFieldSelection sp resolution recordTy field
  pure
    ( atSpan sp (EGetField (Just resultTy) method record' field'),
      resultTy,
      recordCts <> simpleWanteds fieldCts
    )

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
  (methodTy, typeArgs, methodCts) <- instantiateAtLabel sp "getField" resolution (nameText field)
  resultTy <- freshMetaTv
  evidence <- freshEvVar
  let expectedMethodTy = TcFunTy recordTy resultTy
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) evidence (OccurrenceOf "getField") sp
      pending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure (annotateSyntaxMethodName expectedMethodTy evidence pending field, resultTy, methodCts <> [methodEquality])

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
  methodCts <- mapM (predToCt sp methodName) predicates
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
    deferredEquality (left, right) = do
      evidence <- freshEvVar
      pure (mkWantedCt (EqPred left right) evidence (OccurrenceOf methodName) sp)

inferTuple :: Maybe SourceSpan -> Name -> TupleFlavor -> [Maybe Expr] -> TcM (Expr, TcType, WantedConstraints)
inferTuple sp syntax flavor elems = do
  results <- mapM inferElem elems
  let elems' = map (\(expr, _, _) -> expr) results
      tys = map (\(_, ty, _) -> ty) results
      cts = foldMap (\(_, _, elemCts) -> elemCts) results
      n = length tys
  wired <- wiredTupleTyCon flavor n
  -- The wiring gives the full identity of the tuple type constructor.
  -- A bare name lookup can find a different constructor with the same name.
  tc <- registeredWiredTyCon wired
  -- A tuple section such as @(0,)@ is a function of its missing fields.
  -- A boxed tuple has fields of kind Type. A field type can have an open
  -- kind, as a section field or a lambda variable does. Without the kind,
  -- a closed family such as Agda's @Arity (t0 -> t1 -> (t0, t1))@ cannot
  -- match its equation for @a -> b@.
  kindCts <- case flavor of
    Boxed -> do
      kinds <- getKinds
      concat <$> mapM (fieldKind (typeKind kinds)) tys
    Unboxed -> pure []
  let tupleTy = TcTyCon tc tys
      missingTys = [ty | (Nothing, ty, _) <- results]
      sectionTy = foldr TcFunTy tupleTy missingTys
      pending = pendingAnnotation sectionTy tys [] []
  pure (atSpan sp (ETuple (Just (fromTcAnnotation pending)) syntax flavor elems'), sectionTy, cts <> simpleWanteds kindCts)
  where
    fieldKind expected ty = do
      kind <- tcTypeKind ty
      deferred <- unifyDeferring sp (AppOrigin sp) kind expected
      forM deferred $ \(left, right) -> do
        evidence <- freshEvVar
        pure (mkWantedCt (EqPred left right) evidence (AppOrigin sp) sp)
    inferElem Nothing = do
      ty <- freshMetaTv
      pure (Nothing, ty, mempty)
    inferElem (Just e) = do
      (e', ty, cts) <- inferExpr e
      pure (Just e', ty, cts)

-- | An overloaded list applies fromListN to its length and an ordinary list.
--
-- The list syntax name gets the annotation of the ordinary list. The
-- method name gets the method annotation, and the expression gets the
-- result annotation. The method name also gets the cast onto the type that
-- the list uses: a given equality such as @Item l ~ Bool@ can be what makes
-- the method fit the elements.
inferOverloadedList :: Maybe SourceSpan -> Name -> Name -> Resolved -> [Expr] -> TcM (Expr, TcType, WantedConstraints)
inferOverloadedList sp syntax method resolution items = do
  (items', listPending, listTy, listCts) <- inferListParts Nothing sp items
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp "fromListN" resolution
  kinds <- getKinds
  intTyCon <- wiredTyCon tcWiringIntTyCon (typeKind kinds)
  resultTy <- freshMetaTv
  equalityEvidence <- freshEvVar
  let expectedMethodTy = TcFunTy (TcTyCon intTyCon []) (TcFunTy listTy resultTy)
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) equalityEvidence (OccurrenceOf "fromListN") sp
      methodPending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
      resultPending = pendingAnnotation resultTy [] [] []
      list = EList (Just (fromTcAnnotation resultPending)) (annotatePendingName listPending syntax) (Just (annotateSyntaxMethodName expectedMethodTy equalityEvidence methodPending method)) items'
  pure (atSpan sp list, resultTy, listCts <> simpleWanteds (methodCts <> [methodEquality]))

-- | An arithmetic sequence under OverloadedLists applies fromList to an
-- ordinary list.
--
-- The method name gets the method annotation and the cast onto the type
-- that the sequence uses. The expression gets the result annotation.
inferOverloadedSequence :: Maybe SourceSpan -> Name -> Resolved -> ArithSeq -> TcM (Expr, TcType, WantedConstraints)
inferOverloadedSequence sp method resolution arithSeq = do
  (arithSeq', listTy, listCts) <- inferArithSeqNode sp arithSeq
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp "fromList" resolution
  resultTy <- freshMetaTv
  equalityEvidence <- freshEvVar
  let expectedMethodTy = TcFunTy listTy resultTy
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) equalityEvidence (OccurrenceOf "fromList") sp
      methodPending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
      sequence' = EArithSeq (Just resultTy) (Just (annotateSyntaxMethodName expectedMethodTy equalityEvidence methodPending method)) arithSeq'
  pure (atSpan sp sequence', resultTy, listCts <> simpleWanteds (methodCts <> [methodEquality]))

inferList :: Maybe SourceSpan -> Name -> [Expr] -> TcM (Expr, TcType, WantedConstraints)
inferList = inferListWithExpected Nothing

inferListWithExpected :: Maybe TcType -> Maybe SourceSpan -> Name -> [Expr] -> TcM (Expr, TcType, WantedConstraints)
inferListWithExpected expected sp syntax elems = do
  (elems', pending, listTy, cts) <- inferListParts expected sp elems
  pure (atSpan sp (EList (Just (fromTcAnnotation pending)) syntax Nothing elems'), listTy, cts)

-- | Infer an ordinary list. The result has the checked elements, the
-- annotation of the list, the list type, and the constraints.
inferListParts :: Maybe TcType -> Maybe SourceSpan -> [Expr] -> TcM ([Expr], TcAnnotation, TcType, WantedConstraints)
inferListParts expected sp elems = do
  (nilCon, nilInstantiation) <- instantiateListConstructor sp tcWiringNilDataCon
  nilCts <- mapM (predToCt sp (tyConName nilCon)) (instPreds nilInstantiation)
  case elems of
    [] -> do
      let listTy = instType nilInstantiation
          pending = pendingAnnotation listTy (instTypeArgs nilInstantiation) (map ctEvVar nilCts) []
      pure ([], pending, listTy, simpleWanteds nilCts)
    _ -> do
      (consCon, consInstantiation) <- instantiateListConstructor sp tcWiringConsDataCon
      consPredicateCts <- mapM (predToCt sp (tyConName consCon)) (instPreds consInstantiation)
      case instType consInstantiation of
        TcFunTy sourceElemTy (TcFunTy sourceTailTy sourceResultTy) -> do
          case expected of
            Just expectedTy -> do
              let variables = IntSet.fromList (map uniqueKey (concatMap typeMetaVariables (instTypeArgs consInstantiation)))
              reducedExpected <- zonkType expectedTy >>= reduceTypeFamilies
              quickLookUnify variables reducedExpected sourceResultTy
            Nothing -> pure ()
          results <- mapM (inferElem sourceElemTy) elems
          let elemCts = foldMap (\(_, _, cts, _) -> cts) results
              (firstElemTy, firstElemSp) = case results of
                (_, ty, _, elemSp) : _ -> (ty, elemSp)
                [] -> (sourceElemTy, sp)
              pending = pendingAnnotation sourceResultTy [sourceElemTy] [] []
          firstConstructorCt <- constructorEqualityCt firstElemSp firstElemTy sourceElemTy
          nilConstructorCt <- constructorEqualityCt sp (instType nilInstantiation) sourceTailTy
          resultConstructorCt <- constructorEqualityCt sp sourceResultTy sourceTailTy
          elementEqualityCts <- mapM (elementEqualityCt firstElemSp firstElemTy) (drop 1 results)
          -- A given equality can be the only proof that an element has the
          -- element type of the list, as for a checked element. An element
          -- after the first has the type of the first.
          let castFirst = annotateBranchCast sourceElemTy (ctEvVar firstConstructorCt)
              castElement (element, _, _, _) toFirst = castFirst (toFirst element)
              elems' =
                zipWith
                  castElement
                  results
                  (id : map (annotateBranchCast firstElemTy . ctEvVar) elementEqualityCts)
              constructorCts = nilCts <> consPredicateCts <> [firstConstructorCt, nilConstructorCt, resultConstructorCt]
          pure (elems', pending, sourceResultTy, elemCts <> simpleWanteds (elementEqualityCts <> constructorCts))
        _ -> abortTc "the wired list cons constructor has an invalid type"
  where
    inferElem expectedElemTy elemExpr = case expected of
      Just _ -> do
        (elemExpr', elemTy, elemCts) <- checkExpr expectedElemTy elemExpr
        -- A given equality can be the only proof that the element has the
        -- expected element type, so the element takes the cast of that proof.
        equality <- wantedDoEq elemSp expectedElemTy elemTy
        pure (annotateExprCast expectedElemTy (ctEvVar equality) elemExpr', expectedElemTy, elemCts <> simpleWanted equality, elemSp)
      Nothing -> do
        (elemExpr', elemTy, elemCts) <- inferExpr elemExpr
        pure (elemExpr', elemTy, elemCts, elemSp)
      where
        elemSp = exprSpan elemExpr <|> sp
    constructorEqualityCt loc left right = do
      ev <- freshEvVar
      pure (mkWantedCt (EqPred left right) ev (AppOrigin loc) loc)
    elementEqualityCt firstElemSp firstElemTy (_, elemTy, _, elemSp) = do
      ev <- freshEvVar
      pure $
        mkWantedEqCt
          TypeTrace
            { typeTraceType = elemTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ExpressionTypeOrigin elemSp
            }
          TypeTrace
            { typeTraceType = firstElemTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = ListElementTypeOrigin firstElemSp
            }
          ev
          (AppOrigin elemSp)
          elemSp

inferArithSeq :: Maybe SourceSpan -> ArithSeq -> TcM (Expr, TcType, WantedConstraints)
inferArithSeq sp arithSeq = do
  (arithSeq', resultTy, cts) <- inferArithSeqNode sp arithSeq
  pure (atSpan sp (EArithSeq (Just resultTy) Nothing arithSeq'), resultTy, cts)

inferArithSeqNode :: Maybe SourceSpan -> ArithSeq -> TcM (ArithSeq, TcType, WantedConstraints)
inferArithSeqNode sp arithSeq =
  case arithSeq of
    ArithSeqSourceSpan ann inner -> do
      (inner', resultTy, cts) <- inferArithSeqNode sp inner
      pure (ArithSeqSourceSpan ann inner', resultTy, cts)
    _
      | Just resolution <- syntaxResolution =<< arithSeqMethod arithSeq ->
          inferResolvedArithSeq sp resolution arithSeq
      | otherwise -> abortTc "arithmetic sequence is missing its resolved method"

-- | Check an arithmetic sequence with its enumeration method. The method
-- name gets the checked type of the method and the cast onto the type that
-- the sequence uses.
inferResolvedArithSeq :: Maybe SourceSpan -> Resolved -> ArithSeq -> TcM (ArithSeq, TcType, WantedConstraints)
inferResolvedArithSeq sp resolution arithSeq = do
  (arithSeq', argumentTypes, argumentCts) <- inferArithSeqForm arithSeq
  let methodName = displayIdentifier (resolutionIdentifier resolution)
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp methodName resolution
  resultTy <- freshMetaTv
  equalityEvidence <- freshEvVar
  let expectedMethodTy = foldr TcFunTy resultTy argumentTypes
      methodEquality = mkWantedCt (EqPred methodTy expectedMethodTy) equalityEvidence (OccurrenceOf methodName) sp
      methodPending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
      annotated = mapArithSeqMethod (annotateSyntaxMethodName expectedMethodTy equalityEvidence methodPending) arithSeq'
  pure (annotated, resultTy, argumentCts <> simpleWanteds (methodCts <> [methodEquality]))

-- | Instantiate a resolved syntax method such as enumFrom or ifThenElse.
inferResolvedSyntaxMethod :: Maybe SourceSpan -> Text -> Resolved -> TcM (TcType, [TcType], [Ct])
inferResolvedSyntaxMethod sp methodName resolution = do
  mBinder <- lookupResolvedTerm methodName (resolutionTarget resolution)
  case mBinder of
    Just (TcIdBinder scheme _) -> do
      inst <- instantiateWithArgs scheme
      cts <- mapM (predToCt sp methodName) (instPreds inst)
      pure (instType inst, instTypeArgs inst, cts)
    Just (TcMonoIdBinder ty) -> pure (ty, [], [])
    Nothing ->
      abortTc ("resolved " <> T.unpack methodName <> " is missing from the type environment: " <> show (resolutionTarget resolution))

inferArithSeqForm :: ArithSeq -> TcM (ArithSeq, [TcType], WantedConstraints)
inferArithSeqForm arithSeq =
  case arithSeq of
    ArithSeqSourceSpan ann inner -> do
      (inner', types, cts) <- inferArithSeqForm inner
      pure (ArithSeqSourceSpan ann inner', types, cts)
    ArithSeqFrom method from -> inferForm (ArithSeqFrom method) [from]
    ArithSeqFromThen method from thenExpr -> inferForm2 (ArithSeqFromThen method) from thenExpr
    ArithSeqFromTo method from to -> inferForm2 (ArithSeqFromTo method) from to
    ArithSeqFromThenTo method from thenExpr to -> do
      results <- mapM inferExpr [from, thenExpr, to]
      case results of
        [(from', fromTy, fromCts), (thenExpr', thenTy, thenCts), (to', toTy, toCts)] ->
          pure (ArithSeqFromThenTo method from' thenExpr' to', [fromTy, thenTy, toTy], fromCts <> thenCts <> toCts)
        _ -> abortTc "arithmetic sequence has an invalid argument count"
  where
    inferForm constructor expressions = do
      results <- mapM inferExpr expressions
      case results of
        [(expression', ty, cts)] -> pure (constructor expression', [ty], cts)
        _ -> abortTc "arithmetic sequence has an invalid argument count"
    inferForm2 constructor first second = do
      (first', firstTy, firstCts) <- inferExpr first
      (second', secondTy, secondCts) <- inferExpr second
      pure (constructor first' second', [firstTy, secondTy], firstCts <> secondCts)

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

inferListComp :: Maybe SourceSpan -> Expr -> [CompStmt] -> TcM (Expr, TcType, WantedConstraints)
inferListComp sp body quals = do
  listTyCon' <- resolvedListTyCon
  listCompWith listTyCon' sp quals body (inferExpr body)

-- | Check a list comprehension against an expected type. When the expected
-- type is a list type, the body is checked against its element type.
checkListComp :: TcType -> Maybe SourceSpan -> Expr -> [CompStmt] -> TcM (Expr, TcType, WantedConstraints)
checkListComp expected sp body quals = do
  listTyCon' <- resolvedListTyCon
  zonked <- zonkType expected
  case zonked of
    TcTyCon tyCon [elementTy] | tyCon == listTyCon' -> listCompWith listTyCon' sp quals body (checkExpr elementTy body)
    _ -> listCompWith listTyCon' sp quals body (inferExpr body)

listCompWith :: TyCon -> Maybe SourceSpan -> [CompStmt] -> Expr -> TcM (Expr, TcType, WantedConstraints) -> TcM (Expr, TcType, WantedConstraints)
listCompWith listTyCon' sp quals body checkBody = do
  (quals', body', bodyTy, cts) <- inferCompQuals listTyCon' sp quals body checkBody
  let resultTy = TcTyCon listTyCon' [bodyTy]
      pending = pendingAnnotation resultTy [bodyTy] [] []
  pure (atSpan sp (EListComp (Just (fromTcAnnotation pending)) body' quals'), resultTy, cts)

-- | Check a parallel list comprehension. Its desugaring is
--
-- > [e | (vs1, vs2) <- zip [vs1 | quals1] [vs2 | quals2]]
--
-- where @vsi@ is the tuple of the variables of branch @i@ in the order of
-- 'compStmtBinderNames'. A branch with one variable uses the variable and
-- not a tuple. Each branch sees only the outer scope. The variables have
-- monomorphic types in the body.
--
-- The first statement of each branch gets a tuple annotation. The tuple
-- annotation has the tuple type and the types of the variables as type
-- arguments.
inferListCompParallel :: Maybe SourceSpan -> Expr -> [[CompStmt]] -> TcM (Expr, TcType, WantedConstraints)
inferListCompParallel sp body branches = do
  listTyCon' <- resolvedListTyCon
  checked <- mapM (inferBranch listTyCon') branches
  let binders = concat [branchBinders | (_, branchBinders, _) <- checked]
  (body', bodyTy, bodyCts) <-
    foldr (\(key, ty) -> extendTermEnv key (TcMonoIdBinder ty)) (inferExpr body) binders
  let resultTy = TcTyCon listTyCon' [bodyTy]
      pending = pendingAnnotation resultTy [bodyTy] [] []
      branches' = [quals' | (quals', _, _) <- checked]
      branchCts = mconcat [cts | (_, _, cts) <- checked]
  pure (atSpan sp (EListCompParallel (Just (fromTcAnnotation pending)) body' branches'), resultTy, branchCts <> bodyCts)
  where
    inferBranch listTyCon' quals = do
      keys <- mapM resolvedUnqualifiedTermKey (compStmtBinderNames quals)
      binderTys <- mapM (const freshMetaTv) keys
      tupleTy <- recTupleType binderTys
      let branchBinders = zip keys binderTys
      (quals', _, _, cts) <- inferCompQuals listTyCon' sp quals body (finishBranch tupleTy branchBinders)
      let tupleAnn = pendingAnnotation tupleTy binderTys [] []
          annotated =
            case quals' of
              first : rest -> setCompStmtTc (fromTcAnnotation tupleAnn) first : rest
              [] -> []
      pure (annotated, branchBinders, cts)
    -- After the last statement of a branch, equate the type of each
    -- variable of the branch with its tuple field type.
    finishBranch tupleTy branchBinders = do
      cts <- mapM equate branchBinders
      pure (body, tupleTy, simpleWanteds (concat cts))
    equate (key, fieldTy) = do
      binder <- lookupTermKey key
      case binder of
        Just (TcMonoIdBinder boundTy) -> pure <$> wantedDoEq sp boundTy fieldTy
        Just (TcIdBinder (ForAll [] [] boundTy) _) -> pure <$> wantedDoEq sp boundTy fieldTy
        _ -> do
          emitError sp (OtherError "a variable of a parallel list comprehension branch must have a monomorphic type")
          pure []

-- | What comes after the statements of a list comprehension scope.
data CompEnd
  = -- | The head of the comprehension, with its type.
    CompHead Expr TcType
  | -- | The names of the scope of the last statement. A transform statement
    -- comes next, and it takes only the variables out of the scope.
    CompScope LexicalScope

-- | Check the statements of a list comprehension, and then run the action
-- in the scope of their variables. The third argument is the head.
--
-- A transform statement ends the scope of the statements before it. The
-- desugaring of @[e | Q, then f by k, R]@ is
--
-- > [e | vs <- f (\vs -> k) [vs | Q], R]
--
-- where @vs@ is the tuple of the variables of @Q@. Thus @k@, @f@, @R@ and
-- @e@ see the variables of @Q@ with their types, but not the givens of its
-- patterns. GHC has the same rule for @f@, @R@ and @e@.
inferCompQuals :: TyCon -> Maybe SourceSpan -> [CompStmt] -> Expr -> TcM (Expr, TcType, WantedConstraints) -> TcM ([CompStmt], Expr, TcType, WantedConstraints)
inferCompQuals listTyCon' ambient0 quals0 body0 action = do
  outerScope <- getLexicalScope
  segments outerScope [] quals0
  where
    -- The second argument has the variables of the statements before the
    -- current ones.
    segments outerScope seen quals =
      case break isTransformStmt quals of
        (prefix, transformStmt : rest) -> do
          (prefix', end, prefixCts) <- enterClosedScope $ do
            (prefix', end, wantedPrefixCts) <- go ambient0 prefix ((,mempty) . CompScope <$> getLexicalScope)
            (prefix',end,) <$> solveClosedScope wantedPrefixCts
          scope <- case end of
            CompScope scope -> pure scope
            CompHead {} -> getLexicalScope
          let variables = seen <> compStmtBinderNames prefix
          (transformStmt', rebind, transformCts) <- withLexicalScope scope (transform outerScope variables ambient0 transformStmt rest)
          (rest', body', bodyTy, restCts) <- withLexicalScope scope (rebind (segments outerScope variables rest))
          pure (prefix' <> (transformStmt' : rest'), body', bodyTy, prefixCts <> transformCts <> restCts)
        _ -> do
          (quals', end, cts) <- go ambient0 quals $ do
            (body', bodyTy, bodyCts) <- action
            pure (CompHead body' bodyTy, bodyCts)
          case end of
            CompHead body' bodyTy -> pure (quals', body', bodyTy, cts)
            CompScope {} -> abortTc "a list comprehension has no checked head"

    -- The scope of a pattern with givens ends at a transform statement. The
    -- meta variables of its variables then go to the enclosing scope, where
    -- the branch cannot fix them. Thus the branch fixes them first, as for a
    -- local binding group. In @[y | (TInt, x) <- ps, y <- [x], then f]@ with
    -- @x :: a@ and the given @a ~ Int@, the type of @y@ must be @a@, because
    -- the given has no use after the statement.
    solveClosedScope cts
      | null (wcImplications cts) = pure cts
      | otherwise = do
          withClosedScopeGivens (unifyWithoutGivens cts)
          result <- solveTree cts
          pure (WantedConstraints (srResidual result <> inertDicts (srInerts result)) (srImplications result))

    -- Check statements without a transform statement, and then run the
    -- action in their scope.
    go _ [] end = do
      (result, cts) <- end
      pure ([], result, cts)
    go ambient (qual : rest) end =
      case qual of
        CompSourceSpan ann inner -> do
          (stmts', result, cts) <- go (compStmtSpan qual <|> ambient) (inner : rest) end
          case stmts' of
            inner' : rest' -> pure (CompSourceSpan ann inner' : rest', result, cts)
            [] -> pure ([], result, cts)
        CompGen tc pat src -> do
          (src', srcTy, srcCts) <- inferExpr src
          -- A source with a known list type gives its element type to the
          -- pattern, as a case scrutinee does. Then a given of the pattern
          -- relates the types of the enclosing scope, and not a fresh meta
          -- variable. With the outer given @n ~ 'S m@, the generator
          -- @There i <- xs@ with @xs :: [Idx n]@ gives @n ~ 'S n1@, thus
          -- @n1 ~ m@.
          srcZonked <- zonkType srcTy
          elemTy <- case srcZonked of
            TcTyCon tyCon [elementTy] | tyCon == listTyCon' -> pure elementTy
            _ -> freshMetaTv
          -- The type of the body outside the pattern belongs to the
          -- enclosing scope, thus it has the level of that scope.
          outerResultTy <- freshMetaTv
          pushTcLevel $ do
            patCheck <- checkPattern ambient pat elemTy
            ev <- freshEvVar
            let srcSp = exprSpan src <|> ambient
                srcListTy = TcTyCon listTyCon' [elemTy]
                srcListCt = mkWantedCt (EqPred srcTy srcListTy) ev (AppOrigin srcSp) srcSp
                src'' = annotateGeneratorCast srcListTy ev src'
            -- A let statement can use a variable of the pattern, thus the
            -- source fixes the types of the variables before that.
            withClosedScopeGivens (unifyWithoutGivens (srcCts <> simpleWanted srcListCt))
            (rest', result, bodyCts) <- withPatternScope patCheck (go ambient rest end)
            let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
            case result of
              CompHead body' bodyTy
                | not (null (pcGivenCts patCheck) && null (pcSkolems patCheck)) -> do
                    -- As for a case alternative, the type of the body outside
                    -- the pattern is a fresh meta variable, and a wanted
                    -- equality in the branch fixes it. Then the givens can
                    -- replace a skolem of the pattern in that type (see
                    -- 'solvePatternBranch'). In @case xs of (There _ : _) ->
                    -- [i | There i <- xs]@, the outer given gives @i@ a type
                    -- of the enclosing scope.
                    let resultTy = outerResultTy
                    resultEv <- freshEvVar
                    let bodySp = exprSpan body' <|> ambient
                        resultCt = mkWantedCt (EqPred bodyTy resultTy) resultEv (AppOrigin bodySp) bodySp
                    remainingCts <- solvePatternBranch ambient patCheck (bodyCts <> simpleWanted resultCt)
                    pure (CompGen tc pat' src'' : rest', CompHead (annotateBranchCast resultTy resultEv body') resultTy, srcCts <> simpleWanted srcListCt <> remainingCts)
              _ -> do
                remainingCts <- solvePatternBranch ambient patCheck bodyCts
                pure (CompGen tc pat' src'' : rest', result, srcCts <> simpleWanted srcListCt <> remainingCts)
        CompGuard tc guard -> do
          (guard', guardTy, guardCts) <- inferExpr guard
          ev <- freshEvVar
          expectedBoolTy <- boolType
          let guardSp = exprSpan guard <|> ambient
              guardCt = mkWantedCt (EqPred guardTy expectedBoolTy) ev (AppOrigin guardSp) guardSp
          (rest', result, bodyCts) <- go ambient rest end
          pure (CompGuard tc (annotateBranchCast expectedBoolTy ev guard') : rest', result, guardCts <> simpleWanted guardCt <> bodyCts)
        CompLetDecls tc decls -> do
          (decls', (rest', result), _, bodyCts) <-
            inferLocalDecls inferExpr decls $ do
              (rest', result, bodyCts) <- go ambient rest end
              resultTy <- case result of
                CompHead _ bodyTy -> pure bodyTy
                -- The caller needs the type of a body, but a transform
                -- statement is not a body. Nothing reads this type.
                CompScope {} -> freshMetaTv
              pure ((rest', result), resultTy, bodyCts)
          pure (CompLetDecls tc decls' : rest', result, bodyCts)
        _ -> abortTc "a transform statement is not in the scope of the statements before it"

    isTransformStmt stmt = case stmt of
      CompSourceSpan _ inner -> isTransformStmt inner
      CompThen {} -> True
      CompThenBy {} -> True
      CompGroupUsing {} -> True
      CompGroupByUsing {} -> True
      _ -> False

    -- Check a transform statement of TransformListComp. Let @t@ be the
    -- tuple type of the variables of the statements before it. The
    -- function has the type @[t] -> [t]@, or @[t] -> [[t]]@ for a group
    -- statement. A key expression @e@ adds the argument @t -> te@ in
    -- front. After a group statement, each variable has a list type.
    --
    -- The statement gets a tuple annotation. The annotation has the tuple
    -- type, the variable types as type arguments, and the key type as
    -- term argument type.
    --
    -- The function does not see the variables, thus it has the scope of the
    -- comprehension.
    transform outerScope variables ambient qual rest =
      case qual of
        CompSourceSpan ann inner -> do
          (inner', rebind, cts) <- transform outerScope variables (compStmtSpan qual <|> ambient) inner rest
          pure (CompSourceSpan ann inner', rebind, cts)
        CompThen tc function -> transformWith False Nothing function (\_ function' -> CompThen tc function')
        CompThenBy tc function key -> transformWith False (Just key) function (\key' function' -> CompThenBy tc function' (fromMaybe key key'))
        CompGroupUsing tc function -> transformWith True Nothing function (\_ function' -> CompGroupUsing tc function')
        CompGroupByUsing tc key function -> transformWith True (Just key) function (CompGroupByUsing tc . fromMaybe key)
        _ -> abortTc "a statement of a list comprehension is not a transform statement"
      where
        transformWith isGroup maybeKey function rebuild = do
          let qualSp = compStmtSpan qual <|> ambient
              listOf ty = TcTyCon listTyCon' [ty]
          keys <- mapM resolvedUnqualifiedTermKey variables
          binderTys <- mapM (transformBinderType qualSp) keys
          level <- getTcLevel
          promoteTypes level binderTys
          usedLater <- freeVarsCompStmts rest (freeVarsExpr body0)
          usedInKey <- maybe (pure Set.empty) freeVarsExpr maybeKey
          forM_ (zip3 variables keys binderTys) $ \(name, key, ty) ->
            when (key `Set.member` (usedLater <> usedInKey)) $ do
              escapes <- typeEscapes level ty
              when escapes $
                emitError qualSp (OtherError ("the type of the variable " <> T.unpack (unqualifiedNameText name) <> " has an existential type variable, thus the variable cannot have a use after a transform statement"))
          tupleTy <- recTupleType binderTys
          keyPart <- traverse inferExpr maybeKey
          (function', functionTy, functionCts) <- withLexicalScope outerScope (inferExpr function)
          let resultTy
                | isGroup = listOf (listOf tupleTy)
                | otherwise = listOf tupleTy
              keyArgTys = [TcFunTy tupleTy keyTy | (_, keyTy, _) <- maybeToList keyPart]
              expectedTy = foldr TcFunTy (TcFunTy (listOf tupleTy) resultTy) keyArgTys
              functionSp = exprSpan function <|> qualSp
          functionCt <- wantedDoEq functionSp functionTy expectedTy
          let rebind :: TcM a -> TcM a
              rebind action'
                | isGroup = foldr (\(key, ty) -> rebindTermEnv key (TcMonoIdBinder (listOf ty))) action' (zip keys binderTys)
                | otherwise = action'
              keyTys = [keyTy | (_, keyTy, _) <- maybeToList keyPart]
              keyCts = maybe mempty (\(_, _, cts) -> cts) keyPart
              tupleAnn = pendingAnnotation tupleTy binderTys [] keyTys
              qual' = setCompStmtTc (fromTcAnnotation tupleAnn) (rebuild (fmap (\(key', _, _) -> key') keyPart) (annotateTransformCast expectedTy (ctEvVar functionCt) function'))
          pure (qual', rebind, keyCts <> functionCts <> simpleWanted functionCt)

    -- Whether a type mentions a type variable of a scope below the given
    -- level.
    typeEscapes (TcLevel level) ty = do
      zonked <- zonkType ty
      or <$> mapM (fmap (> level) . readSkolemLevel) (typeTyVars zonked)

    transformBinderType sp key = do
      binder <- lookupTermKey key
      case binder of
        Just (TcMonoIdBinder ty) -> pure ty
        Just (TcIdBinder (ForAll [] [] ty) _) -> pure ty
        _ -> do
          emitError sp (OtherError "a variable before a TransformListComp statement must have a monomorphic type")
          freshMetaTv

resolvedListTyCon :: TcM TyCon
resolvedListTyCon = listTyConOfWiring

inferDo :: Maybe SourceSpan -> DoFlavor -> [DoStmt Expr] -> TcM (Expr, TcType, WantedConstraints)
inferDo sp flavor stmts
  | isMonadicDoFlavor flavor = do
      (stmts', resultTy, cts) <- inferDoStmts sp stmts
      pure (atSpan sp (EDo (Just resultTy) stmts' flavor), resultTy, cts)
  | otherwise = do
      emitError sp (OtherError ("unsupported do flavor in TC MVP: " ++ show flavor))
      resultTy <- freshMetaTv
      pure (EDo Nothing stmts flavor, resultTy, mempty)

-- | Whether a do block uses the methods that its statements name. The
-- resolver puts each recursive segment of an @mdo@ block into a @rec@
-- statement, so an @mdo@ block is the same as a plain do block here. The
-- resolver gives each statement of a qualified do block the methods of
-- its module qualifier.
isMonadicDoFlavor :: DoFlavor -> Bool
isMonadicDoFlavor flavor =
  case flavor of
    DoPlain -> True
    DoMdo -> True
    DoQualified _ -> True
    DoQualifiedMdo _ -> True
    _ -> False

inferDoStmts :: Maybe SourceSpan -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferDoStmts = inferDoStmtsWith Nothing

-- | What comes after the statements of a do block.
data DoEnd
  = -- | The last statement is the result of the block.
    DoEndLast
  | -- | The statements are the body of a recursive group. After the last
    -- statement, this action gives the type of the block and the
    -- constraints that connect the group variables with the knot.
    DoEndRec (TcM (TcType, [Ct]))

inferDoStmtsWith :: Maybe TcType -> Maybe SourceSpan -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferDoStmtsWith = inferDoStmtsEnd DoEndLast

inferDoStmtsEnd :: DoEnd -> Maybe TcType -> Maybe SourceSpan -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferDoStmtsEnd end expected sp stmts =
  case (stmts, end) of
    ([], DoEndRec finish) -> do
      (resultTy, cts) <- finish
      pure ([], resultTy, simpleWanteds cts)
    ([], DoEndLast) -> do
      emitError sp (OtherError "empty do block in TC MVP")
      resultTy <- freshMetaTv
      pure ([], resultTy, mempty)
    ([stmt], DoEndLast) -> inferLastDoStmt expected sp stmt
    (stmt : rest, _) -> inferDoStmt end expected sp stmt rest

inferLastDoStmt :: Maybe TcType -> Maybe SourceSpan -> DoStmt Expr -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferLastDoStmt expected ambient stmt =
  case stmt of
    DoSourceSpan ann inner -> do
      (stmts', resultTy, cts) <- inferLastDoStmt expected (doStmtSpan stmt <|> ambient) inner
      case stmts' of
        [inner'] -> pure ([DoSourceSpan ann inner'], resultTy, cts)
        _ -> pure (stmts', resultTy, cts)
    DoRecKnot knot inner -> inferLastWrapped (DoRecKnot knot) inner
    DoExpr method body -> do
      (body', bodyTy, cts) <- maybe (inferExprAt ambient body) (`checkExpr` body) expected
      case expected of
        Nothing -> pure ([DoExpr method body'], bodyTy, cts)
        Just expectedTy -> do
          -- The continuation must have the type that the do method requires.
          equality <- wantedDoEq ambient expectedTy bodyTy
          pure ([DoExpr method (annotateExprCast expectedTy (ctEvVar equality) body')], expectedTy, cts <> simpleWanted equality)
    _ -> do
      emitError ambient (OtherError "the last statement in a do block must be an expression")
      resultTy <- freshMetaTv
      pure ([stmt], resultTy, mempty)
  where
    inferLastWrapped wrap inner = do
      (stmts', resultTy, cts) <- inferLastDoStmt expected ambient inner
      case stmts' of
        [inner'] -> pure ([wrap inner'], resultTy, cts)
        _ -> pure (stmts', resultTy, cts)

inferDoStmt :: DoEnd -> Maybe TcType -> Maybe SourceSpan -> DoStmt Expr -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferDoStmt end expected ambient stmt rest =
  case stmt of
    _
      | Just parts <- recStmtParts stmt ->
          inferRecStmt end expected ambient parts rest
    DoBind (Just (DoBindMethods method failure)) pat action
      | Just resolution <- syntaxResolution method ->
          inferResolvedDoBind end expected ambient method resolution (resolvedFailure =<< failure) pat action rest
    DoExpr (Just method) action
      | Just resolution <- syntaxResolution method ->
          inferResolvedDoExpr end expected ambient method resolution action rest
    DoSourceSpan ann inner -> do
      (stmts', resultTy, cts) <- inferDoStmt end expected (doStmtSpan stmt <|> ambient) inner rest
      case stmts' of
        inner' : rest' -> pure (DoSourceSpan ann inner' : rest', resultTy, cts)
        [] -> pure ([], resultTy, cts)
    DoRecKnot knot inner -> inferWrapped (DoRecKnot knot) inner
    DoBind methods pat action -> do
      monadTy <- freshMetaTv
      itemTy <- freshMetaTv
      resultItemTy <- freshMetaTv
      (action', actionTy, actionCts) <- inferExprAt ambient action
      pushTcLevel $ do
        patCheck <- checkPattern ambient pat itemTy
        (rest', resultTy, restCts) <-
          withPatternScope patCheck (inferDoStmtsEnd end expected ambient rest)
        actionEq <- wantedDoEq ambient actionTy (TcAppTy monadTy itemTy)
        resultEq <- wantedDoEq ambient resultTy (TcAppTy monadTy resultItemTy)
        monadCt <- wantedMonad ambient monadTy
        let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
        remainingCts <- solvePatternBranch ambient patCheck restCts
        pure
          ( DoBind methods pat' action' : rest',
            resultTy,
            actionCts <> remainingCts <> simpleWanteds [actionEq, resultEq, monadCt]
          )
    DoExpr method action -> do
      monadTy <- freshMetaTv
      itemTy <- freshMetaTv
      resultItemTy <- freshMetaTv
      (action', actionTy, actionCts) <- inferExprAt ambient action
      (rest', resultTy, restCts) <- inferDoStmtsEnd end expected ambient rest
      actionEq <- wantedDoEq ambient actionTy (TcAppTy monadTy itemTy)
      resultEq <- wantedDoEq ambient resultTy (TcAppTy monadTy resultItemTy)
      monadCt <- wantedMonad ambient monadTy
      pure
        ( DoExpr method action' : rest',
          resultTy,
          actionCts <> restCts <> simpleWanteds [actionEq, resultEq, monadCt]
        )
    DoLetDecls decls -> do
      (decls', rest', resultTy, cts) <-
        inferLocalDecls inferExpr decls $ do
          (rest', resultTy, restCts) <- inferDoStmtsEnd end expected ambient rest
          pure (rest', resultTy, restCts)
      pure (DoLetDecls decls' : rest', resultTy, cts)
    DoRecStmt _ _ _ -> do
      emitError ambient (OtherError "a rec statement without its resolved methods")
      (rest', resultTy, cts) <- inferDoStmtsEnd end expected ambient rest
      pure (stmt : rest', resultTy, cts)
  where
    resolvedFailure failure = (,) failure <$> syntaxResolution failure
    inferWrapped wrap inner = do
      (stmts', resultTy, cts) <- inferDoStmt end expected ambient inner rest
      case stmts' of
        inner' : rest' -> pure (wrap inner' : rest', resultTy, cts)
        [] -> pure ([], resultTy, cts)

-- | The parts of a @rec@ statement that the resolver gives: the @mfix@,
-- @return@, and @>>=@ methods of its desugaring, the knot variables of a
-- segment of an @mdo@ block, and its statements.
data RecStmtParts = RecStmtParts
  { recMfix :: !(Name, Resolved),
    recReturn :: !(Name, Resolved),
    recBind :: !(Name, Resolved),
    recKnot :: !(Maybe (RecKnotVariables, Set.Set Entity)),
    recStmts :: ![DoStmt Expr]
  }

recStmtParts :: DoStmt Expr -> Maybe RecStmtParts
recStmtParts stmt =
  case stmt of
    DoRecKnot variablesKnot@(RecKnotVariables variables) (DoRecStmt _ (Just methods) stmts) ->
      parts (Just (variablesKnot, variables)) methods stmts
    DoRecStmt _ (Just methods) stmts -> parts Nothing methods stmts
    _ -> Nothing
  where
    parts knot (DoRecMethods mfix return' bind) stmts =
      RecStmtParts
        <$> method mfix
        <*> method return'
        <*> method bind
        <*> pure knot
        <*> pure stmts
    method name = (,) name <$> syntaxResolution name

-- | Check a @rec@ statement. Its desugaring is
--
-- > vs <- mfix (\ ~vs -> do { stmts; return vs })
--
-- where @vs@ is the tuple of the knot variables in the order of
-- 'recStmtBinderNames'. A group with one variable uses the variable and not
-- a tuple. The knot variables are all the group variables, but a segment
-- of an @mdo@ block has a 'RecKnotVariables' annotation that can give
-- fewer. The knot variables have monomorphic types in the group and after
-- it.
-- A let statement of the group can generalize a variable. Then the
-- statements after the let statement can use it at more than one type,
-- and the knot takes one instance of it, as in GHC.
--
-- The method names of the statement get the checked types of the @mfix@,
-- @return@, and @>>=@ methods. The statement gets a tuple annotation. The
-- tuple annotation has the tuple type, the types of
-- the variables as type arguments, and the type of the statement block as
-- its only term argument type. Last, each generalized variable has the
-- occurrence annotation of the variable at the knot. The 'RecKnotVariables' annotation stays next
-- to the statements.
inferRecStmt :: DoEnd -> Maybe TcType -> Maybe SourceSpan -> RecStmtParts -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferRecStmt end expected ambient parts rest = do
  let groupNames = recStmtBinderNames (recStmts parts)
  groupKeys <- mapM resolvedUnqualifiedTermKey groupNames
  let inKnot key = maybe True (Set.member key . snd) (recKnot parts)
      (names, keys) = unzip (filter (inKnot . snd) (zip groupNames groupKeys))
  binderTys <- mapM (const freshMetaTv) keys
  monadTy <- freshMetaTv
  tupleTy <- recTupleType binderTys
  let (mfixName, mfixResolution) = recMfix parts
      (returnName, returnResolution) = recReturn parts
      (bindName, bindResolution) = recBind parts
      innerTy = TcAppTy monadTy tupleTy
      knotTy = TcFunTy tupleTy innerTy
      mfixTy = TcFunTy knotTy innerTy
  (mfixPending, mfixEv, mfixCts) <- inferDoMethod ambient "mfix" mfixResolution mfixTy
  (returnPending, returnEv, returnCts) <- inferDoMethod ambient "return" returnResolution knotTy
  prepareScrutinee (mfixCts <> returnCts)
  (stmts', _, innerCts) <-
    withRecBinders (zip keys binderTys) $
      inferDoStmtsEnd (DoEndRec (finishRecGroup ambient innerTy (zip3 names keys binderTys))) (Just innerTy) ambient (recStmts parts)
  knotOccurrences <- takeRecKnotOccurrences keys
  restExpected <- freshMetaTv
  blockTy <- maybe freshMetaTv pure expected
  let bindTy = TcFunTy innerTy (TcFunTy (TcFunTy tupleTy restExpected) blockTy)
  (bindPending, bindEv, bindCts) <- inferDoMethod ambient ">>=" bindResolution bindTy
  prepareScrutinee bindCts
  (rest', restTy, restCts) <-
    withLocalKeys [(key, TcMonoIdBinder ty) | (key, ty) <- zip keys binderTys] $
      inferDoStmtsEnd end (Just restExpected) ambient rest
  resultEquality <- wantedDoEq ambient restTy restExpected
  let tuplePending = pendingAnnotation tupleTy binderTys [] [innerTy]
      methods' =
        DoRecMethods
          (annotateSyntaxMethodName mfixTy mfixEv mfixPending mfixName)
          (annotateSyntaxMethodName knotTy returnEv returnPending returnName)
          (annotateSyntaxMethodName bindTy bindEv bindPending bindName)
      recTc = TcRecStmt (fromTcAnnotation tuplePending) [(key, fromTcAnnotation occurrence) | (key, occurrence) <- knotOccurrences]
      stmt' = maybe id (DoRecKnot . fst) (recKnot parts) (DoRecStmt (Just recTc) (Just methods') stmts')
  pure
    ( stmt' : rest',
      blockTy,
      simpleWanteds (mfixCts <> returnCts) <> innerCts <> simpleWanteds bindCts <> restCts <> simpleWanted resultEquality
    )
  where
    withLocalKeys binders action = foldr (uncurry extendTermEnv) action binders

-- | The type of the knot of a recursive group: the unit type for no
-- variable, the type of the variable for one variable, and a tuple type for
-- more variables.
recTupleType :: [TcType] -> TcM TcType
recTupleType tys =
  case tys of
    [ty] -> pure ty
    _ -> do
      kinds <- getKinds
      wired <- wiredTupleTyCon Boxed (length tys)
      tc <- mkWiredTyCon wired (foldr (KFun . const (typeKind kinds)) (typeKind kinds) tys)
      pure (TcTyCon tc tys)

-- | After the last statement of a recursive group, equate the type of each
-- group variable that the statements bound with its knot type. A let
-- statement can generalize a variable. Then the knot takes one instance of
-- the variable, and 'inferRecStmt' keeps the occurrence annotation of that
-- instance.
finishRecGroup :: Maybe SourceSpan -> TcType -> [(UnqualifiedName, Entity, TcType)] -> TcM (TcType, [Ct])
finishRecGroup sp innerTy binders = do
  cts <- mapM equate binders
  pure (innerTy, concat cts)
  where
    equate (name, key, knotTy) = do
      binder <- lookupTermKey key
      case binder of
        Just (TcMonoIdBinder boundTy) -> pure <$> wantedDoEq sp boundTy knotTy
        Just (TcIdBinder (ForAll [] [] boundTy) _) -> pure <$> wantedDoEq sp boundTy knotTy
        Just TcIdBinder {} -> do
          (pending, boundTy, cts) <- inferNameOccurrence sp (qualifyName Nothing name)
          mapM_ (recordRecKnotOccurrence key) pending
          equality <- wantedDoEq sp boundTy knotTy
          pure (cts <> [equality])
        Nothing -> abortTc ("rec group variable missing from type environment: " <> show key)

-- | Check an expression statement with its @>>@ method.
inferResolvedDoExpr :: DoEnd -> Maybe TcType -> Maybe SourceSpan -> Name -> Resolved -> Expr -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferResolvedDoExpr end expected ambient method resolution action rest = do
  restExpected <- freshMetaTv
  blockTy <- maybe freshMetaTv pure expected
  (action', actionTy, actionCts) <- inferExprAt ambient action
  let thenTy = TcFunTy actionTy (TcFunTy restExpected blockTy)
  (pending, methodEv, methodCts) <- inferDoMethod ambient ">>" resolution thenTy
  prepareScrutinee (wcSimple actionCts <> methodCts)
  (rest', restTy, restCts) <- inferDoStmtsEnd end (Just restExpected) ambient rest
  resultEquality <- wantedDoEq ambient restTy restExpected
  let stmt' = DoExpr (Just (annotateSyntaxMethodName thenTy methodEv pending method)) action'
  pure (stmt' : rest', blockTy, actionCts <> restCts <> simpleWanteds (methodCts <> [resultEquality]))

-- | Check a bind statement. The resolver gives the @fail@ method when the
-- pattern can fail as far as its syntax tells. When the constructors of
-- the pattern make it irrefutable, the method is dropped. Otherwise the
-- desugaring calls it in the default alternative, so its result type is
-- the type of the rest of the block.
inferResolvedDoBind ::
  DoEnd ->
  Maybe TcType ->
  Maybe SourceSpan ->
  Name ->
  Resolved ->
  Maybe (Name, Resolved) ->
  Pattern ->
  Expr ->
  [DoStmt Expr] ->
  TcM ([DoStmt Expr], TcType, WantedConstraints)
inferResolvedDoBind end expected ambient method resolution failMethod pat action rest = do
  itemTy <- freshMetaTv
  restExpected <- freshMetaTv
  blockTy <- maybe freshMetaTv pure expected
  (action', actionTy, actionCts) <- inferExprAt ambient action
  let bindTy = TcFunTy actionTy (TcFunTy (TcFunTy itemTy restExpected) blockTy)
  (pending, methodEv, methodCts) <- inferDoMethod ambient ">>=" resolution bindTy
  prepareScrutinee (wcSimple actionCts <> methodCts)
  pushTcLevel $ do
    patCheck <- checkPattern ambient pat itemTy
    (rest', restTy, restCts) <-
      withPatternScope patCheck (inferDoStmtsEnd end (Just restExpected) ambient rest)
    resultEquality <- wantedDoEq ambient restTy restExpected
    failure <-
      case failMethod of
        Nothing -> pure Nothing
        Just (failName, failResolution) -> do
          canFail <- patternCanFail (Just itemTy) pat
          if canFail
            then do
              messageTy <- stringType
              let failTy = TcFunTy messageTy restExpected
              (failPending, failEv, failCts) <- inferDoMethod ambient "fail" failResolution failTy
              pure (Just (annotateSyntaxMethodName failTy failEv failPending failName, failCts))
            else pure Nothing
    let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
        methods' = DoBindMethods (annotateSyntaxMethodName bindTy methodEv pending method) (fst <$> failure)
        failCts = maybe [] snd failure
        stmt' = DoBind (Just methods') pat' action'
    remainingCts <- solvePatternBranch ambient patCheck (restCts <> simpleWanted resultEquality)
    pure (stmt' : rest', blockTy, actionCts <> remainingCts <> simpleWanteds (methodCts <> failCts))

-- | The constraint that equates the argument of a literal method with the
-- resolved type of the literal.
--
-- The list is empty when the built-in scope does not give that type.
resolvedLiteralCts :: Maybe SourceSpan -> Resolved -> TcType -> TcM [Ct]
resolvedLiteralCts sp literalResolution argumentTy = do
  maybeInfo <- lookupResolvedTypeSyntax literalResolution
  case maybeInfo of
    Nothing -> pure []
    Just info -> do
      ev <- freshEvVar
      pure [mkWantedCt (EqPred argumentTy (TcTyCon (tciTyCon info) [])) ev (LitOrigin sp) sp]

-- | The types that each command of one @proc@ expression uses.
data CmdEnv = CmdEnv
  { -- | The arrow type @a@ of the @proc@ expression.
    cmdArrow :: !TcType,
    -- | The unit type, which is the type of an empty argument stack.
    cmdUnit :: !TcType,
    -- | The kind @Type@ of the argument and the result of an arrow.
    cmdTypeKind :: !TcType,
    -- | The type constructor of a pair. A stack with an argument of the
    -- type @t@ on a stack of the type @stk@ has the type @(t, stk)@.
    cmdPair :: !TyCon,
    -- | The methods of the @proc@ expression before their check. An
    -- operand of a control operator checks them for its own arrow type.
    cmdMethods :: !(Maybe ProcMethods)
  }

-- | The type @(left, right)@.
cmdPairType :: CmdEnv -> TcType -> TcType -> TcType
cmdPairType env left right = TcTyCon (cmdPair env) [left, right]

-- | The type @a b c@ of an arrow from @b@ to @c@.
cmdArrowType :: CmdEnv -> TcType -> TcType -> TcType
cmdArrowType env input = mkAppTy (mkAppTy (cmdArrow env) input)

-- | Infer the type of @proc pat -> cmd@. For a fresh arrow type @a@, the
-- pattern has a type @b@ and the command has a result type @c@. The
-- expression then has the type @a b c@.
--
-- The command is not an expression: it has no type of its own. It has a
-- result type and the type of its argument stack. See 'checkCmd'.
inferProc :: Maybe SourceSpan -> Maybe ProcMethods -> Pattern -> Cmd -> TcM (Expr, TcType, WantedConstraints)
inferProc sp methods pat command = do
  kinds <- getKinds
  let star = typeKind kinds
  arrowTy <- freshMetaTvOfKind (KFun star (KFun star star))
  inputTy <- freshMetaTvOfKind star
  outputTy <- freshMetaTvOfKind star
  stackTy <- unitType
  pairTyCon <- registeredWiredTyCon =<< wiredTupleTyCon Boxed 2
  let env = CmdEnv {cmdArrow = arrowTy, cmdUnit = stackTy, cmdTypeKind = star, cmdPair = pairTyCon, cmdMethods = methods}
  (methods', eitherTyCon, methodCts) <-
    case methods of
      Just table -> do
        (table', eitherTyCon, cts) <- checkProcMethods sp env pairTyCon table
        pure (Just table', eitherTyCon, cts)
      Nothing -> do
        emitError sp (OtherError "a proc expression without its resolved methods")
        pure (Nothing, Nothing, mempty)
  pushTcLevel $ do
    patCheck <- checkPattern sp pat inputTy
    (command', commandCts) <- withPatternScope patCheck (checkCmd sp env stackTy outputTy command)
    remainingCts <- solvePatternBranch sp patCheck commandCts
    let pat' = annotateLambdaPattern (pcBindings patCheck) inputTy (checkedPattern patCheck)
        procTy = cmdArrowType env inputTy outputTy
    pure (atSpan sp (EProc (Just (TcProc procTy arrowTy stackTy pairTyCon eitherTyCon)) methods' pat' command'), procTy, methodCts <> remainingCts)

-- | Check the methods of a @proc@ expression against their polytypes for
-- the arrow type of the expression. Each checked method abstracts over the
-- type variables of its polytype, as a higher-rank argument does. Thus the
-- desugarer can apply the method to the types of each environment that it
-- makes. The type checker does not know these types.
--
-- The result also has the type constructor @Either@ of a choice. It comes
-- from the type of the @Left@ constructor that the resolver gives.
checkProcMethods :: Maybe SourceSpan -> CmdEnv -> TyCon -> ProcMethods -> TcM (ProcMethods, Maybe TyCon, WantedConstraints)
checkProcMethods sp env pairTyCon (ProcMethods arr compose first app choice loop) = do
  b <- freshSkolemTvOfKind "b" (cmdTypeKind env)
  c <- freshSkolemTvOfKind "c" (cmdTypeKind env)
  d <- freshSkolemTvOfKind "d" (cmdTypeKind env)
  let tb = TcTyVar b
      tc = TcTyVar c
      td = TcTyVar d
      arrow = cmdArrowType env
      pair left right = TcTyCon pairTyCon [left, right]
      forAll binders body = foldr TcForAllTy body binders
      arrTy = forAll [b, c] (TcFunTy (TcFunTy tb tc) (arrow tb tc))
      composeTy = forAll [b, c, d] (TcFunTy (arrow tb tc) (TcFunTy (arrow tc td) (arrow tb td)))
      firstTy = forAll [b, c, d] (TcFunTy (arrow tb tc) (arrow (pair tb td) (pair tc td)))
      appTy = forAll [b, c] (arrow (pair (arrow tb tc) tb) tc)
      loopTy = forAll [b, c, d] (TcFunTy (arrow (pair tb td) (pair tc td)) (arrow tb tc))
  (arr', arrCts) <- checkHigherRankArgument sp arrTy arr
  (compose', composeCts) <- checkHigherRankArgument sp composeTy compose
  (first', firstCts) <- checkHigherRankArgument sp firstTy first
  (app', appCts) <-
    case app of
      Nothing -> pure (Nothing, mempty)
      Just method -> Bifunctor.first Just <$> checkHigherRankArgument sp appTy method
  (choice', eitherTyCon, choiceCts) <-
    case choice of
      Nothing -> pure (Nothing, Nothing, mempty)
      Just (ProcChoice method left right) -> do
        (_, leftTy, _) <- inferExpr left
        zonkedLeftTy <- zonkType leftTy
        case zonkedLeftTy of
          TcFunTy _ (TcTyCon eitherTyCon [_, _]) -> do
            let sumTy l r = TcTyCon eitherTyCon [l, r]
                choiceTy = forAll [b, c, d] (TcFunTy (arrow tb td) (TcFunTy (arrow tc td) (arrow (sumTy tb tc) td)))
                leftSigma = forAll [b, c] (TcFunTy tb (sumTy tb tc))
                rightSigma = forAll [b, c] (TcFunTy tc (sumTy tb tc))
            (method', methodCts) <- checkHigherRankArgument sp choiceTy method
            (left', leftCts) <- checkHigherRankArgument sp leftSigma left
            (right', rightCts) <- checkHigherRankArgument sp rightSigma right
            pure (Just (ProcChoice method' left' right'), Just eitherTyCon, methodCts <> leftCts <> rightCts)
          _ -> do
            emitError sp (OtherError "the Left constructor of a proc expression does not have the type b -> Either b c")
            pure (choice, Nothing, mempty)
  (loop', loopCts) <-
    case loop of
      Nothing -> pure (Nothing, mempty)
      Just method -> Bifunctor.first Just <$> checkHigherRankArgument sp loopTy method
  pure (ProcMethods arr' compose' first' app' choice' loop', eitherTyCon, arrCts <> composeCts <> firstCts <> appCts <> choiceCts <> loopCts)

-- | Check an arrow command. A command of the arrow type @a@ has an
-- argument stack of the type @stk@ and a result of the type @c@. With an
-- environment of the type @env@, its desugaring is an arrow of the type
-- @a (env, stk) c@. The type checker does not make the environment.
--
-- The checked command has a 'CmdTc' wrapper with the two types.
checkCmd :: Maybe SourceSpan -> CmdEnv -> TcType -> TcType -> Cmd -> TcM (Cmd, WantedConstraints)
checkCmd ambient env stackTy resultTy command =
  case command of
    CmdSourceSpan ann inner -> do
      (inner', cts) <- checkCmd (knownSourceSpan ann <|> ambient) env stackTy resultTy inner
      pure (CmdSourceSpan ann inner', cts)
    CmdTc _ inner -> checkCmd ambient env stackTy resultTy inner
    CmdTop _ inner -> checkCmd ambient env stackTy resultTy inner
    CmdPar inner -> do
      (inner', cts) <- checkCmd ambient env stackTy resultTy inner
      pure (typed (CmdPar inner'), cts)
    -- The arrow takes only the argument: it does not get the stack. The
    -- two forms have the same types. The resolver gives them different
    -- scopes, and the desugarer uses @app@ for @-\<\<@.
    CmdArrApp arrow appType argument -> do
      argumentTy <- freshMetaTvOfKind (cmdTypeKind env)
      (arrow', arrowCts) <- checkCmdExpr ambient (cmdArrowType env argumentTy resultTy) arrow
      (argument', argumentCts) <- checkCmdExpr ambient argumentTy argument
      pure (typed (CmdArrApp arrow' appType argument'), arrowCts <> argumentCts)
    CmdLet decls body -> do
      (decls', body', _, cts) <-
        inferLocalDecls inferExpr decls $ do
          (body', bodyCts) <- checkCmd ambient env stackTy resultTy body
          pure (body', resultTy, bodyCts)
      pure (typed (CmdLet decls' body'), cts)
    -- A do command takes no arguments.
    CmdDo stmts -> do
      stackEq <- wantedDoEq ambient stackTy (cmdUnit env)
      (stmts', cts) <- checkCmdStmts ambient env resultTy Nothing stmts
      pure (typed (CmdDo stmts'), simpleWanted stackEq <> cts)
    -- Each branch has the stack and the result of the command.
    CmdIf condition thenCommand elseCommand -> do
      boolTy <- boolType
      (condition', conditionCts) <- checkCmdExpr ambient boolTy condition
      (thenCommand', thenCts) <- checkCmd ambient env stackTy resultTy thenCommand
      (elseCommand', elseCts) <- checkCmd ambient env stackTy resultTy elseCommand
      pure (typed (CmdIf condition' thenCommand' elseCommand'), conditionCts <> thenCts <> elseCts)
    -- The argument goes on the stack of the command.
    CmdApp inner argument -> do
      argumentTy <- freshMetaTvOfKind (cmdTypeKind env)
      (argument', argumentCts) <- checkCmdExpr ambient argumentTy argument
      (inner', innerCts) <- checkCmd ambient env (cmdPairType env argumentTy stackTy) resultTy inner
      pure (typed (CmdApp inner' argument'), argumentCts <> innerCts)
    -- Each pattern takes one argument from the stack.
    CmdLam pats body -> do
      argumentTys <- mapM (const (freshMetaTvOfKind (cmdTypeKind env))) pats
      restTy <- freshMetaTvOfKind (cmdTypeKind env)
      stackEq <- wantedDoEq ambient stackTy (foldr (cmdPairType env) restTy argumentTys)
      pushTcLevel $ do
        patCheck <- checkFunctionPatterns ambient (zip pats argumentTys)
        (body', bodyCts) <- withPatternScope patCheck (checkCmd ambient env restTy resultTy body)
        remainingCts <- solvePatternBranch ambient patCheck bodyCts
        let pats' = zipWith (annotateLambdaPattern (pcBindings patCheck)) argumentTys (pcPatterns patCheck)
        pure (typed (CmdLam pats' body'), simpleWanted stackEq <> remainingCts)
    -- A control operator takes the arrow of each operand and gives the
    -- arrow of the command. It must accept each environment type, because
    -- only the desugarer knows the environment. Each operand can have an
    -- arrow type and a stack of its own.
    CmdInfix left operator right -> do
      environment <- freshSkolemTvOfKind "e" (cmdTypeKind env)
      let star = cmdTypeKind env
          arrowKind = KFun star (KFun star star)
          operandTy arrowTy operandStackTy operandResultTy =
            mkAppTy (mkAppTy arrowTy (cmdPairType env (TcTyVar environment) operandStackTy)) operandResultTy
      leftArrowTy <- freshMetaTvOfKind arrowKind
      leftStackTy <- freshMetaTvOfKind star
      leftResultTy <- freshMetaTvOfKind star
      rightArrowTy <- freshMetaTvOfKind arrowKind
      rightStackTy <- freshMetaTvOfKind star
      rightResultTy <- freshMetaTvOfKind star
      let operatorTy =
            TcForAllTy
              environment
              ( TcFunTy
                  (operandTy leftArrowTy leftStackTy leftResultTy)
                  (TcFunTy (operandTy rightArrowTy rightStackTy rightResultTy) (operandTy (cmdArrow env) stackTy resultTy))
              )
      (operator', operatorCts) <- checkHigherRankArgument ambient operatorTy operator
      (left', leftCts) <- checkCmdTop ambient env leftArrowTy leftStackTy leftResultTy left
      (right', rightCts) <- checkCmdTop ambient env rightArrowTy rightStackTy rightResultTy right
      pure (typed (CmdInfix left' operator' right'), operatorCts <> leftCts <> rightCts)
    CmdCase scrutinee alternatives -> do
      (scrutinee', scrutineeTy, scrutineeCts) <- inferExpr scrutinee
      prepareScrutinee (wcSimple scrutineeCts)
      results <- mapM (checkCmdAlt ambient env stackTy resultTy scrutineeTy) alternatives
      pure (typed (CmdCase scrutinee' (map fst results)), scrutineeCts <> foldMap snd results)
    -- The resolver gives an error for the control operator form. Thus, the
    -- type checker does not get this form from a resolved module.
    CmdArrForm {} -> do
      emitError ambient (OtherError "unsupported command form in TC MVP: CmdArrForm")
      pure (command, mempty)
  where
    -- The parser gives no span to some commands. The checked command then
    -- gets the span of the syntax around it, as a checked expression does.
    typed = maybe id CmdSourceSpan ambient . CmdTc (TcCmd stackTy resultTy)

-- | Check an operand of a control operator. The operand has the given
-- arrow type, so the methods of the @proc@ expression get a check for that
-- type. The checked operand has a 'CmdTop' wrapper with these methods.
checkCmdTop :: Maybe SourceSpan -> CmdEnv -> TcType -> TcType -> TcType -> Cmd -> TcM (Cmd, WantedConstraints)
checkCmdTop ambient env arrowTy stackTy resultTy command = do
  let operandEnv = env {cmdArrow = arrowTy}
  (command', commandCts) <- checkCmd ambient operandEnv stackTy resultTy command
  case cmdMethods env of
    -- The proc expression gave the error.
    Nothing -> pure (command', commandCts)
    Just table -> do
      (table', eitherTyCon, methodCts) <- checkProcMethods ambient operandEnv (cmdPair env) table
      pure (CmdTop (TcCmdTop arrowTy table' eitherTyCon) command', methodCts <> commandCts)

-- | Check one alternative of a case command. The pattern has the type of
-- the scrutinee. Each command of the alternative has the stack and the
-- result of the case command.
checkCmdAlt :: Maybe SourceSpan -> CmdEnv -> TcType -> TcType -> TcType -> CaseAlt Cmd -> TcM (CaseAlt Cmd, WantedConstraints)
checkCmdAlt ambient env stackTy resultTy scrutineeTy (CaseAlt altAnns pat rhs) = do
  let branchSp = knownSourceSpan altAnns <|> ambient
      body = checkCmd branchSp env stackTy resultTy
      withDecls maybeDecls action =
        case maybeDecls of
          Nothing -> do
            (result, cts) <- action
            pure (Nothing, result, cts)
          Just decls -> do
            (decls', result, _, cts) <-
              inferLocalDecls inferExpr decls $ do
                (result, cts) <- action
                pure (result, resultTy, cts)
            pure (Just decls', result, cts)
      guarded guardedRhs = do
        let sp = knownSourceSpan (guardedRhsSourceSpan guardedRhs) <|> branchSp
        (qualifiers', body', cts) <- inferGuardQualifiers inferExpr sp resultTy (guardedRhsGuards guardedRhs) (body (guardedRhsBody guardedRhs))
        pure (guardedRhs {guardedRhsGuards = qualifiers', guardedRhsBody = body'}, cts)
      checkRhsCmd =
        case rhs of
          UnguardedRhs anns infos command maybeDecls -> do
            (decls', command', cts) <- withDecls maybeDecls (body command)
            pure (UnguardedRhs anns infos command' decls', cts)
          GuardedRhss anns infos guardedRhss maybeDecls -> do
            (decls', guardedRhss', cts) <-
              withDecls maybeDecls $ do
                results <- mapM guarded guardedRhss
                pure (map fst results, foldMap snd results)
            pure (GuardedRhss anns infos guardedRhss' decls', cts)
  pushTcLevel $ do
    patCheck <- checkPattern branchSp pat scrutineeTy
    (rhs', rhsCts) <- withPatternScope patCheck checkRhsCmd
    remainingCts <- solvePatternBranch branchSp patCheck rhsCts
    let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
    pure (CaseAlt altAnns pat' rhs', remainingCts)

-- | Check an expression of a command against its expected type. A given
-- equality can be the only proof that the expression has that type, so the
-- expression takes the cast of that proof.
checkCmdExpr :: Maybe SourceSpan -> TcType -> Expr -> TcM (Expr, WantedConstraints)
checkCmdExpr ambient expected expr = do
  let sp = exprSpan expr <|> ambient
  (expr', actual, cts) <- checkExpr expected expr
  equality <- wantedDoEq sp expected actual
  pure (annotateExprCast expected (ctEvVar equality) expr', cts <> simpleWanted equality)

-- | What comes after the last statement of a list of command statements.
-- A do command has nothing: its last statement gives the result. A @rec@
-- statement has an action that gives more constraints.
type CmdEnd = Maybe (TcM [Ct])

-- | Check the statements of a do command. Without an end action, the last
-- statement is a command that gives the result of the block.
checkCmdStmts :: Maybe SourceSpan -> CmdEnv -> TcType -> CmdEnd -> [DoStmt Cmd] -> TcM ([DoStmt Cmd], WantedConstraints)
checkCmdStmts ambient env resultTy end stmts =
  case stmts of
    [] ->
      case end of
        Just finish -> ([],) . simpleWanteds <$> finish
        Nothing -> do
          emitError ambient (OtherError "a do command has no statements")
          pure ([], mempty)
    stmt : rest -> checkCmdStmt ambient env resultTy end stmt rest

-- | Check one statement of a do command and the statements after it. The
-- binders of the statement are in scope in the statements after it.
checkCmdStmt :: Maybe SourceSpan -> CmdEnv -> TcType -> CmdEnd -> DoStmt Cmd -> [DoStmt Cmd] -> TcM ([DoStmt Cmd], WantedConstraints)
checkCmdStmt ambient env resultTy end stmt rest =
  case stmt of
    DoSourceSpan ann inner -> do
      (stmts', cts) <- checkCmdStmt (knownSourceSpan ann <|> ambient) env resultTy end inner rest
      case stmts' of
        inner' : rest' -> pure (DoSourceSpan ann inner' : rest', cts)
        [] -> pure ([], cts)
    DoRecKnot ann inner -> do
      (stmts', cts) <- checkCmdStmt ambient env resultTy end inner rest
      case stmts' of
        inner' : rest' -> pure (DoRecKnot ann inner' : rest', cts)
        [] -> pure ([], cts)
    DoExpr method body
      | isLast -> do
          (body', cts) <- checkCmd ambient env (cmdUnit env) resultTy body
          pure ([DoExpr method body'], cts)
      | otherwise -> do
          itemTy <- freshMetaTvOfKind (cmdTypeKind env)
          (body', bodyCts) <- checkCmd ambient env (cmdUnit env) itemTy body
          (rest', restCts) <- checkCmdStmts ambient env resultTy end rest
          pure (DoExpr method body' : rest', bodyCts <> restCts)
    _
      | isLast -> do
          emitError ambient (OtherError "the last statement of a do command must be a command")
          pure ([stmt], mempty)
    DoBind methods pat body -> do
      itemTy <- freshMetaTvOfKind (cmdTypeKind env)
      (body', bodyCts) <- checkCmd ambient env (cmdUnit env) itemTy body
      pushTcLevel $ do
        patCheck <- checkPattern ambient pat itemTy
        (rest', restCts) <- withPatternScope patCheck (checkCmdStmts ambient env resultTy end rest)
        remainingCts <- solvePatternBranch ambient patCheck restCts
        let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
        pure (DoBind methods pat' body' : rest', bodyCts <> remainingCts)
    DoLetDecls decls -> do
      (decls', rest', _, cts) <-
        inferLocalDecls inferExpr decls $ do
          (rest', restCts) <- checkCmdStmts ambient env resultTy end rest
          pure (rest', resultTy, restCts)
      pure (DoLetDecls decls' : rest', cts)
    -- Each variable of the group has one type in all the statements of the
    -- group. The statements of the group see the variables before their
    -- binders. The @loop@ method gives their values back to the group.
    DoRecStmt checked methods inner -> do
      keys <- mapM resolvedUnqualifiedTermKey (recStmtBinderNames inner)
      binderTys <- mapM (const (freshMetaTvOfKind (cmdTypeKind env))) keys
      let binders = zip keys binderTys
      (inner', innerCts) <-
        withRecBinders binders $
          checkCmdStmts ambient env (cmdUnit env) (Just (finishCmdRecGroup ambient binders)) inner
      (rest', restCts) <-
        foldr (\(key, ty) -> extendTermEnv key (TcMonoIdBinder ty)) (checkCmdStmts ambient env resultTy end rest) binders
      pure (DoRecStmt checked methods inner' : rest', innerCts <> restCts)
  where
    isLast = null rest && isNothing end

-- | After the last statement of a recursive group of a do command, equate
-- the type of each group variable that the statements bound with its type
-- in the group. The desugarer puts the variables in one value for the
-- @loop@ method, so a variable cannot have a polytype.
finishCmdRecGroup :: Maybe SourceSpan -> [(Entity, TcType)] -> TcM [Ct]
finishCmdRecGroup sp binders = concat <$> mapM equate binders
  where
    equate (key, groupTy) = do
      binder <- lookupTermKey key
      case binder of
        Just (TcMonoIdBinder boundTy) -> pure <$> wantedDoEq sp boundTy groupTy
        Just (TcIdBinder (ForAll [] [] boundTy) _) -> pure <$> wantedDoEq sp boundTy groupTy
        Just _ -> do
          emitError sp (OtherError "a rec statement of a do command cannot bind a variable with a polytype")
          pure []
        Nothing -> pure []

-- | Instantiate the method that sequences a do statement and equate it with
-- the expected type. The evidence of that equality is the cast the
-- desugarer puts on the method: a given equality can be what makes the
-- method fit the statement.
inferDoMethod :: Maybe SourceSpan -> Text -> Resolved -> TcType -> TcM (TcAnnotation, EvVar, [Ct])
inferDoMethod sp methodName resolution expectedTy = do
  (methodTy, typeArgs, methodCts) <- inferResolvedSyntaxMethod sp methodName resolution
  ev <- freshEvVar
  let methodEq = mkWantedCt (EqPred methodTy expectedTy) ev (OccurrenceOf methodName) sp
      pending = pendingAnnotation methodTy typeArgs (map ctEvVar methodCts) []
  pure (pending, ev, methodCts <> [methodEq])

wantedDoEq :: Maybe SourceSpan -> TcType -> TcType -> TcM Ct
wantedDoEq sp actual expected = do
  ev <- freshEvVar
  pure (mkWantedCt (EqPred actual expected) ev (AppOrigin sp) sp)

wantedMonad :: Maybe SourceSpan -> TcType -> TcM Ct
wantedMonad sp monadTy = do
  ev <- freshEvVar
  maybeMonad <- lookupTyCon "Monad"
  case maybeMonad of
    Just monadInfo -> pure (mkWantedCt (ClassPred (tciTyCon monadInfo) [monadTy]) ev (AppOrigin sp) sp)
    Nothing -> abortTc "missing checked type constructor for Monad"

compStmtSpan :: CompStmt -> Maybe SourceSpan
compStmtSpan compStmt =
  case compStmt of
    CompSourceSpan ann _ -> knownSourceSpan ann
    _ -> Nothing

doStmtSpan :: DoStmt body -> Maybe SourceSpan
doStmtSpan stmt =
  case stmt of
    DoSourceSpan ann _ -> knownSourceSpan ann
    _ -> Nothing

rhsExprSpan :: Rhs Expr -> Maybe SourceSpan
rhsExprSpan rhs =
  case rhs of
    UnguardedRhs anns _ expr _ -> exprSpan expr <|> knownSourceSpan anns
    GuardedRhss anns _ _ _ -> knownSourceSpan anns

exprSpan :: Expr -> Maybe SourceSpan
exprSpan expr =
  case expr of
    ESourceSpan ann inner ->
      knownSourceSpan ann <|> exprSpan inner
    ETc _ inner -> exprSpan inner
    _ -> Nothing

nameToText :: Name -> Text
nameToText n = case nameQualifier n of
  Nothing -> nameText n
  Just q -> q <> "." <> nameText n

-- | Whether an argument is a variable, without an application.
-- | A variable, or an application with a variable at its head, as @flip
-- fmap m@. GHC's quick look also looks into such an argument.
isVariableApplication :: Expr -> Bool
isVariableApplication expr =
  case expr of
    EApp fun _ -> isVariableApplication fun
    ETypeApp fun _ -> isVariableApplication fun
    EParen inner -> isVariableApplication inner
    EPragma _ inner -> isVariableApplication inner
    ESourceSpan _ inner -> isVariableApplication inner
    ETc _ inner -> isVariableApplication inner
    _ -> isBareVariable expr

isBareVariable :: Expr -> Bool
isBareVariable expr =
  case expr of
    EVar {} -> True
    EParen inner -> isBareVariable inner
    EPragma _ inner -> isBareVariable inner
    ESourceSpan _ inner -> isBareVariable inner
    ETc _ inner -> isBareVariable inner
    _ -> False
