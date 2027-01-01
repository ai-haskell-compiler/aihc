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

import Aihc.Resolve (RecKnotVariables (..), Resolved (..), displayIdentifier)
import Aihc.Tc.Annotations (TcAnnotated (..), TcAnnotation (..), TcRecStmt (..), pendingAnnotation)
import Aihc.Tc.Condition (anyM)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), RecordHead (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generate.Bind
  ( checkGuardedRhss,
    checkLocalDecls,
    freeVarsCompStmts,
    freeVarsExpr,
    inferGuardQualifiers,
    inferGuardedRhss,
    inferLocalDecls,
    localSigToScheme,
    prepareScrutinee,
  )
import Aihc.Tc.Generate.Expr.Name
  ( annotateOperatorCast,
    annotatePendingName,
    checkSyntaxMethod,
    inferFieldSelection,
    inferGetFieldProjection,
    inferImplicitParam,
    inferNameOccurrence,
    inferOperator,
    inferOverloadedLabel,
    inferOverloadedLiteral,
    inferPrimitiveLiteral,
    inferVar,
    instantiateExprAt,
    instantiateListConstructor,
    isVariableLabel,
    literalResult,
    primitiveLiteralTypeName,
    recordConApplication,
    resolvedListTyCon,
    setLiteralTc,
  )
import Aihc.Tc.Generate.Expr.Spine
  ( ArgPlan (..),
    ArgState (..),
    SpineFrame (..),
    SpineHead (..),
    SpineStep (..),
    checksExpectedResult,
    collectSpine,
    frameNeedsExpectedType,
    guidedArgument,
    hasQualifiedGivens,
    instantiatedTypeArgs,
    isBareVariable,
    isConstructorArgument,
    isGuardedArgument,
    isMonadicDoFlavor,
    isSectionArgument,
    isTypeArgFrame,
    isVariableApplication,
    mentionsOpenFamily,
    mentionsPolyType,
    nameTypeArgs,
    pendingTypeArgs,
    prefixOperatorHead,
    qualifiedArgument,
    requiredTypeFrames,
    spineHasQualifiedParameter,
    spineResultType,
    syntaxResolution,
    uniqueKey,
    visibleTypeArgs,
  )
import Aihc.Tc.Generate.Expr.Subsume
  ( atSpan,
    checkInferredHigherRankArgument,
    contextGivesEquality,
    finishHigherRankArgument,
    givenEqualityArgumentScope,
    instantiateSigmaType,
    skolemizeSigmaType,
    subsumeToExpected,
  )
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Generate.PatternBranch (solvePatternBranch)
import Aihc.Tc.Generate.Record (recordFieldLabel, recordHeadNameSyntax, recordUpdateHeads, synthesizedRecordLocal)
import Aihc.Tc.Instantiate (Instantiation (..))
import Aihc.Tc.Kind (checkSurfaceType, explicitForallNames, scopedSigTyVars, tcTypeKind, unboxedSumType)
import Aihc.Tc.Monad
import Aihc.Tc.QuickLook (metaVariables, quickLookUnify)
import Aihc.Tc.Solve (SolveResult (..), solveTree, typeTyVars, unifyWithoutGivens)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reduceTypeFamilies, typeMentionsFamily)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax
  ( noSourceSpan,
    SourceSpan,
    ArithSeq (..),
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
    FloatType (..),
    GuardedRhs (..),
    LambdaCaseAlt (..),
    LiteralSyntax (..),
    Name (..),
    NumericType (..),
    Pattern (..),
    PatternTc (..),
    ProcChoice (..),
    ProcMethods (..),
    RecordField (..),
    Rhs (..),
    TcCmd (..),
    TcCmdTop (..),
    TcProc (..),
    TupleFlavor (..),
    Type (..),
    UnqualifiedName (..),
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
import Aihc.Tc.Unify (unifyDeferring, unifyDeferringUnderGivens)
import Aihc.Tc.Zonk (zonkType)
import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, mfilter, when, zipWithM)
import Data.Bifunctor qualified as Bifunctor
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (nubBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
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
      spliceCt <- wantedEq sp spliceTy (TcAppTy monad resultTy)
      pure (simpleWanted spliceCt <> cts)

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
  instantiationCts <- mapM (newWanted (OccurrenceOf "<expression>") sp) predicates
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
        let variables = IntSet.fromList (map uniqueKey (concatMap metaVariables (instantiatedTypeArgs expr)))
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
              equality <- wantedEq sp resultType bodyType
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
              underEqualityGiven <- any isEqualityPred <$> getGivenPredicates
              let recordType = TcTyConApp tyCon kindArguments' inputs
              deferred <-
                if underEqualityGiven
                  then unifyDeferringUnderGivens sp scrutineeType recordType
                  else unifyDeferring sp (AppOrigin sp) scrutineeType recordType
              shapeCts <- mapM (uncurry (wantedEq sp)) deferred
              pure (TcTyConApp tyCon kindArguments' outputs, shapeCts)
        _ -> (,[]) <$> freshMetaTv
    tyVarsIn ty = case ty of
      TcTyVar variable -> variable : tyVarsIn (tvKind variable)
      _ -> foldMapTypeParts (const mempty) tyVarsIn ty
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
      QuantifiedPred _ antecedents consequent -> any (predMentions universal) (consequent : antecedents)
      _ -> anyPredPart (const False) (typeMentionsTyVar universal) predicate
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
    let pats' = map (annotatePatternBindings (pcBindings patCheck)) (pcPatterns patCheck)
    rhsCt <- wantedEq sp rhsTy resTy
    remainingCts <- solvePatternBranch sp patCheck (rhsCts <> simpleWanted rhsCt)
    pure (alt {lambdaCaseAltPats = pats', lambdaCaseAltRhs = annotateRhsCast resTy (ctEvVar rhsCt) rhs'}, remainingCts)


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
  let instantiationVariables = IntSet.fromList (map uniqueKey (concatMap metaVariables headInstantiationArgs))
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
      cts <- mapM (newWanted (OccurrenceOf "<application>") sp) predicates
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
            cts <- mapM (newWanted (OccurrenceOf "<application>") sp) predicates
            let pending = pendingAnnotation instantiated typeArgs (map ctEvVar cts) []
                fresh = IntSet.fromList (map uniqueKey (concatMap metaVariables typeArgs))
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
            arrowCt <- wantedEq sp instantiatedFunTy arrowTy
            -- A given equality can be what gives the function an arrow
            -- type, and then FC needs the cast the proof carries. The
            -- annotation is dropped again when the proof is reflexivity.
            pure (argTy, resTy, [arrowCt], Just (arrowTy, ctEvVar arrowCt))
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
                    && not (any (typeMentionsFamily family) (zonkedArgTy : zonkedExpectedArgTy : concat [[left, right] | (left, right) <- sectionEqualities]))
                sectionEqualities = [(left, right) | isSectionArgument arg, ct <- wcSimple argCts, EqPred left right <- [ctPred ct]]
                argumentVariables
                  | mentionsPolyType zonkedArgTy || familyFree || (isVariableApplication arg && not (isPolyType zonkedExpectedArgTy) && (isBareVariable arg || not (any (mentionsOpenFamily family) [zonkedArgTy, zonkedExpectedArgTy]))) =
                      IntSet.fromList
                        [ key
                        | Unique key <- metaVariables zonkedArgTy <> concat [metaVariables left <> metaVariables right | (left, right) <- sectionEqualities],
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
                eqCt <- wantedEq sp expectedArgTy argTy
                -- A given equality can be what makes the argument fit, and
                -- then FC needs the cast the proof carries. The annotation
                -- is dropped again when the proof is reflexivity.
                pure (annotateExprCast expectedArgTy (ctEvVar eqCt) arg', cts, simpleWanted eqCt)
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
  let operatorTy = TcFunTy innerTy resultTy
      pending = pendingAnnotation resultTy [] [] []
  wanted <- wantedEq sp opTy operatorTy
  let op'' = annotateOperatorCast operatorTy (ctEvVar wanted) op'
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
      let sectionTy = TcFunTy argumentTy resultTy
          operatorTy = TcFunTy innerTy sectionTy
          pending = pendingAnnotation sectionTy [] [] [argumentTy]
      wanted <- wantedEq sp opTy operatorTy
      let op'' = annotateOperatorCast operatorTy (ctEvVar wanted) op'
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
      let sectionTy = TcFunTy argumentTy resultTy
          operatorTy = TcFunTy argumentTy (TcFunTy innerTy resultTy)
          pending = pendingAnnotation sectionTy [] [] [argumentTy]
      wanted <- wantedEq sp opTy operatorTy
      let op'' = annotateOperatorCast operatorTy (ctEvVar wanted) op'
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
  expectedBoolTy <- boolType
  condCt <- wantedEq sp condTy expectedBoolTy
  thenCt <- wantedEq sp thenTy resultTy
  elseCt <- wantedEq sp elseTy resultTy
  let cond'' = annotateBranchCast expectedBoolTy (ctEvVar condCt) cond'
      thenE'' = annotateBranchCast resultTy (ctEvVar thenCt) thenE'
      elseE'' = annotateBranchCast resultTy (ctEvVar elseCt) elseE'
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
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- checkSyntaxMethod sp "ifThenElse" resolution (TcFunTy condTy (TcFunTy thenTy (TcFunTy elseTy resultTy)))
  pure
    ( atSpan sp (EIf (Just resultTy) (Just (annotateMethod method)) cond' thenE' elseE'),
      resultTy,
      condCts <> thenCts <> elseCts <> simpleWanteds methodCts
    )

-- | Negation applies the resolved negate method to its operand.
--
-- The method name gets the method annotation and the cast onto the type
-- that the negation uses. The expression gets the result annotation. The
-- desugarer applies the method to the operand.
inferNegate :: Maybe SourceSpan -> Name -> Resolved -> Expr -> TcM (Expr, TcType, WantedConstraints)
inferNegate sp method resolution inner = do
  (inner', innerTy, innerCts) <- inferExpr inner
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- checkSyntaxMethod sp "negate" resolution (TcFunTy innerTy resultTy)
  pure
    ( atSpan sp (ENegate (Just resultTy) (annotateMethod method) inner'),
      resultTy,
      innerCts <> simpleWanteds methodCts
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
  siteTy <- freshMetaTv
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- checkSyntaxMethod sp "staticForm" resolution (TcFunTy siteTy (TcFunTy innerTy resultTy))
  pure
    ( atSpan sp (EStatic (Just resultTy) (annotateMethod method) inner'),
      resultTy,
      innerCts <> simpleWanteds methodCts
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
      mapM (uncurry (wantedEq sp)) deferred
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
  kinds <- getKinds
  intTyCon <- wiredTyCon tcWiringIntTyCon (typeKind kinds)
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- checkSyntaxMethod sp "fromListN" resolution (TcFunTy (TcTyCon intTyCon []) (TcFunTy listTy resultTy))
  let resultPending = pendingAnnotation resultTy [] [] []
      list = EList (Just (fromTcAnnotation resultPending)) (annotatePendingName listPending syntax) (Just (annotateMethod method)) items'
  pure (atSpan sp list, resultTy, listCts <> simpleWanteds methodCts)

-- | An arithmetic sequence under OverloadedLists applies fromList to an
-- ordinary list.
--
-- The method name gets the method annotation and the cast onto the type
-- that the sequence uses. The expression gets the result annotation.
inferOverloadedSequence :: Maybe SourceSpan -> Name -> Resolved -> ArithSeq -> TcM (Expr, TcType, WantedConstraints)
inferOverloadedSequence sp method resolution arithSeq = do
  (arithSeq', listTy, listCts) <- inferArithSeqNode sp arithSeq
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- checkSyntaxMethod sp "fromList" resolution (TcFunTy listTy resultTy)
  let sequence' = EArithSeq (Just resultTy) (Just (annotateMethod method)) arithSeq'
  pure (atSpan sp sequence', resultTy, listCts <> simpleWanteds methodCts)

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
  nilCts <- mapM (newWanted (OccurrenceOf (tyConName nilCon)) sp) (instPreds nilInstantiation)
  case elems of
    [] -> do
      let listTy = instType nilInstantiation
          pending = pendingAnnotation listTy (instTypeArgs nilInstantiation) (map ctEvVar nilCts) []
      pure ([], pending, listTy, simpleWanteds nilCts)
    _ -> do
      (consCon, consInstantiation) <- instantiateListConstructor sp tcWiringConsDataCon
      consPredicateCts <- mapM (newWanted (OccurrenceOf (tyConName consCon)) sp) (instPreds consInstantiation)
      case instType consInstantiation of
        TcFunTy sourceElemTy (TcFunTy sourceTailTy sourceResultTy) -> do
          case expected of
            Just expectedTy -> do
              let variables = IntSet.fromList (map uniqueKey (concatMap metaVariables (instTypeArgs consInstantiation)))
              reducedExpected <- zonkType expectedTy >>= reduceTypeFamilies
              quickLookUnify variables reducedExpected sourceResultTy
            Nothing -> pure ()
          results <- mapM (inferElem sourceElemTy) elems
          let elemCts = foldMap (\(_, _, cts, _) -> cts) results
              (firstElemTy, firstElemSp) = case results of
                (_, ty, _, elemSp) : _ -> (ty, elemSp)
                [] -> (sourceElemTy, sp)
              pending = pendingAnnotation sourceResultTy [sourceElemTy] [] []
          firstConstructorCt <- wantedEq firstElemSp firstElemTy sourceElemTy
          nilConstructorCt <- wantedEq sp (instType nilInstantiation) sourceTailTy
          resultConstructorCt <- wantedEq sp sourceResultTy sourceTailTy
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
        equality <- wantedEq elemSp expectedElemTy elemTy
        pure (annotateExprCast expectedElemTy (ctEvVar equality) elemExpr', expectedElemTy, elemCts <> simpleWanted equality, elemSp)
      Nothing -> do
        (elemExpr', elemTy, elemCts) <- inferExpr elemExpr
        pure (elemExpr', elemTy, elemCts, elemSp)
      where
        elemSp = exprSpan elemExpr <|> sp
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
  resultTy <- freshMetaTv
  (annotateMethod, methodCts) <- checkSyntaxMethod sp methodName resolution (foldr TcFunTy resultTy argumentTypes)
  let annotated = mapArithSeqMethod annotateMethod arithSeq'
  pure (annotated, resultTy, argumentCts <> simpleWanteds methodCts)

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
        Just (TcMonoIdBinder boundTy) -> pure <$> wantedEq sp boundTy fieldTy
        Just (TcIdBinder (ForAll [] [] boundTy) _) -> pure <$> wantedEq sp boundTy fieldTy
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
            let srcListTy = TcTyCon listTyCon' [elemTy]
            srcListCt <- wantedEq (exprSpan src <|> ambient) srcTy srcListTy
            let src'' = annotateGeneratorCast srcListTy (ctEvVar srcListCt) src'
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
                    resultCt <- wantedEq (exprSpan body' <|> ambient) bodyTy resultTy
                    remainingCts <- solvePatternBranch ambient patCheck (bodyCts <> simpleWanted resultCt)
                    pure (CompGen tc pat' src'' : rest', CompHead (annotateBranchCast resultTy (ctEvVar resultCt) body') resultTy, srcCts <> simpleWanted srcListCt <> remainingCts)
              _ -> do
                remainingCts <- solvePatternBranch ambient patCheck bodyCts
                pure (CompGen tc pat' src'' : rest', result, srcCts <> simpleWanted srcListCt <> remainingCts)
        CompGuard tc guard -> do
          (guard', guardTy, guardCts) <- inferExpr guard
          expectedBoolTy <- boolType
          guardCt <- wantedEq (exprSpan guard <|> ambient) guardTy expectedBoolTy
          (rest', result, bodyCts) <- go ambient rest end
          pure (CompGuard tc (annotateBranchCast expectedBoolTy (ctEvVar guardCt) guard') : rest', result, guardCts <> simpleWanted guardCt <> bodyCts)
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
          functionCt <- wantedEq functionSp functionTy expectedTy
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

inferDo :: Maybe SourceSpan -> DoFlavor -> [DoStmt Expr] -> TcM (Expr, TcType, WantedConstraints)
inferDo sp flavor stmts
  | isMonadicDoFlavor flavor = do
      (stmts', resultTy, cts) <- inferDoStmts sp stmts
      pure (atSpan sp (EDo (Just resultTy) stmts' flavor), resultTy, cts)
  | otherwise = do
      emitError sp (OtherError ("unsupported do flavor in TC MVP: " ++ show flavor))
      resultTy <- freshMetaTv
      pure (EDo Nothing stmts flavor, resultTy, mempty)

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
          equality <- wantedEq ambient expectedTy bodyTy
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
        actionEq <- wantedEq ambient actionTy (TcAppTy monadTy itemTy)
        resultEq <- wantedEq ambient resultTy (TcAppTy monadTy resultItemTy)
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
      actionEq <- wantedEq ambient actionTy (TcAppTy monadTy itemTy)
      resultEq <- wantedEq ambient resultTy (TcAppTy monadTy resultItemTy)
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
  (annotateMfix, mfixCts) <- checkSyntaxMethod ambient "mfix" mfixResolution mfixTy
  (annotateReturn, returnCts) <- checkSyntaxMethod ambient "return" returnResolution knotTy
  prepareScrutinee (mfixCts <> returnCts)
  (stmts', _, innerCts) <-
    withRecBinders (zip keys binderTys) $
      inferDoStmtsEnd (DoEndRec (finishRecGroup ambient innerTy (zip3 names keys binderTys))) (Just innerTy) ambient (recStmts parts)
  knotOccurrences <- takeRecKnotOccurrences keys
  restExpected <- freshMetaTv
  blockTy <- maybe freshMetaTv pure expected
  let bindTy = TcFunTy innerTy (TcFunTy (TcFunTy tupleTy restExpected) blockTy)
  (annotateBind, bindCts) <- checkSyntaxMethod ambient ">>=" bindResolution bindTy
  prepareScrutinee bindCts
  (rest', restTy, restCts) <-
    withLocalKeys [(key, TcMonoIdBinder ty) | (key, ty) <- zip keys binderTys] $
      inferDoStmtsEnd end (Just restExpected) ambient rest
  resultEquality <- wantedEq ambient restTy restExpected
  let tuplePending = pendingAnnotation tupleTy binderTys [] [innerTy]
      methods' =
        DoRecMethods
          (annotateMfix mfixName)
          (annotateReturn returnName)
          (annotateBind bindName)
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
        Just (TcMonoIdBinder boundTy) -> pure <$> wantedEq sp boundTy knotTy
        Just (TcIdBinder (ForAll [] [] boundTy) _) -> pure <$> wantedEq sp boundTy knotTy
        Just TcIdBinder {} -> do
          (pending, boundTy, cts) <- inferNameOccurrence sp (qualifyName Nothing name)
          mapM_ (recordRecKnotOccurrence key) pending
          equality <- wantedEq sp boundTy knotTy
          pure (cts <> [equality])
        Nothing -> abortTc ("rec group variable missing from type environment: " <> show key)

-- | Check an expression statement with its @>>@ method.
inferResolvedDoExpr :: DoEnd -> Maybe TcType -> Maybe SourceSpan -> Name -> Resolved -> Expr -> [DoStmt Expr] -> TcM ([DoStmt Expr], TcType, WantedConstraints)
inferResolvedDoExpr end expected ambient method resolution action rest = do
  restExpected <- freshMetaTv
  blockTy <- maybe freshMetaTv pure expected
  (action', actionTy, actionCts) <- inferExprAt ambient action
  let thenTy = TcFunTy actionTy (TcFunTy restExpected blockTy)
  (annotateMethod, methodCts) <- checkSyntaxMethod ambient ">>" resolution thenTy
  prepareScrutinee (wcSimple actionCts <> methodCts)
  (rest', restTy, restCts) <- inferDoStmtsEnd end (Just restExpected) ambient rest
  resultEquality <- wantedEq ambient restTy restExpected
  let stmt' = DoExpr (Just (annotateMethod method)) action'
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
  (annotateMethod, methodCts) <- checkSyntaxMethod ambient ">>=" resolution bindTy
  prepareScrutinee (wcSimple actionCts <> methodCts)
  pushTcLevel $ do
    patCheck <- checkPattern ambient pat itemTy
    (rest', restTy, restCts) <-
      withPatternScope patCheck (inferDoStmtsEnd end (Just restExpected) ambient rest)
    resultEquality <- wantedEq ambient restTy restExpected
    failure <-
      case failMethod of
        Nothing -> pure Nothing
        Just (failName, failResolution) -> do
          canFail <- patternCanFail (Just itemTy) pat
          if canFail
            then do
              messageTy <- stringType
              let failTy = TcFunTy messageTy restExpected
              (annotateFail, failCts) <- checkSyntaxMethod ambient "fail" failResolution failTy
              pure (Just (annotateFail failName, failCts))
            else pure Nothing
    let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
        methods' = DoBindMethods (annotateMethod method) (fst <$> failure)
        failCts = maybe [] snd failure
        stmt' = DoBind (Just methods') pat' action'
    remainingCts <- solvePatternBranch ambient patCheck (restCts <> simpleWanted resultEquality)
    pure (stmt' : rest', blockTy, actionCts <> remainingCts <> simpleWanteds (methodCts <> failCts))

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
      stackEq <- wantedEq ambient stackTy (cmdUnit env)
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
      stackEq <- wantedEq ambient stackTy (foldr (cmdPairType env) restTy argumentTys)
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
  equality <- wantedEq sp expected actual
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
        Just (TcMonoIdBinder boundTy) -> pure <$> wantedEq sp boundTy groupTy
        Just (TcIdBinder (ForAll [] [] boundTy) _) -> pure <$> wantedEq sp boundTy groupTy
        Just _ -> do
          emitError sp (OtherError "a rec statement of a do command cannot bind a variable with a polytype")
          pure []
        Nothing -> pure []

wantedMonad :: Maybe SourceSpan -> TcType -> TcM Ct
wantedMonad sp monadTy = do
  maybeMonad <- lookupTyCon "Monad"
  case maybeMonad of
    Just monadInfo -> newWanted (AppOrigin sp) sp (ClassPred (tciTyCon monadInfo) [monadTy])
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
