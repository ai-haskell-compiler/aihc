{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared type-checking support for term patterns.
module Aihc.Tc.Generate.Pattern
  ( PatternCheck (..),
    patternWanteds,
    constructorVisibleTyVars,
    PatternTyVar (..),
    bindPatternTyVar,
    withPatternTyVars,
    annotatePatternBindings,
    castPatternBinders,
    reannotatePatternBinders,
    checkPattern,
    checkPatterns,
    checkFunctionPatterns,
    splitMatchType,
    checkedPattern,
    patternBinderNames,
    patternCanFail,
    recStmtBinderNames,
    compStmtBinderNames,
    withPatternBindings,
    withPatternScope,
  )
where

import Aihc.Resolve (Resolved (..), resolvedOf)
import Aihc.Tc.Annotations (CastDirection (..), TcAnnotated (..), TcAnnotation (..), pendingAnnotation, pendingCast, pendingMatchArityCast, pendingTypeLambdaAnnotation)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), PatSynInfo (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (Coercion (Refl), EvTerm (..), EvVar)
import {-# SOURCE #-} Aihc.Tc.Generate.Expr (checkExpr, inferExprAt)
import Aihc.Tc.Generate.Record (lookupRecordHead, orderRecordFields, synthesizedRecordLocal)
import Aihc.Tc.Instantiate (Instantiation (..), instantiateWithArgs)
import Aihc.Tc.Kind (checkSurfaceType, freeTypeVars, freshKindMeta, tcTypeKind, unboxedSumType)
import Aihc.Tc.Monad
import Aihc.Tc.QuickLook (metaVariables, predicateMetaVariables)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reduceTypeFamilies, typeMentionsFamily)
import Aihc.Tc.Syntax
  ( noSourceSpan, SourceSpan,
    TyVarBinder (..),
    BuiltinCon (..),
    CompStmt (..),
    Decl (..),
    DoStmt (..),
    Expr (..),
    ExprTc (ExprAbs),
    FloatType (..),
    ListMatch (..),
    Literal (..),
    LiteralMatch (..),
    Match (..),
    NPlusKMatch (..),
    Name (..),
    NumericType (..),
    OverloadedLiteralMatch (..),
    Pattern (..),
    PatternTc (..),
    RecordField (..),
    SourceSpan,
    TupleFlavor (..),
    Type (TSourceSpan, TContext, TForall, TParen),
    UnqualifiedName (..),
    ValueDecl (..),
    addNameCast,
    addNameTc,
    annotateFunCast,
    knownSourceSpan,
    nameText,
    peelDeclSourceSpan,
    peelLiteralSourceSpan,
    peelPatternSourceSpan,
    qualifyName,
    resolvedBinderEntity,
  )
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, unless, when)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The variables that a pattern binds, in source order. Every pattern form
-- that can hold a sub-pattern is walked, so a tuple, list, record, view,
-- or signature pattern in a binding position lists the same binders as a
-- constructor pattern.
patternBinderNames :: Pattern -> [UnqualifiedName]
patternBinderNames pat =
  case pat of
    PSourceSpan _ inner -> patternBinderNames inner
    PTc _ inner -> patternBinderNames inner
    PVar name -> [name]
    PTypeBinder _ -> []
    PTypeSyntax _ _ -> []
    PWildcard -> []
    PLit _ _ -> []
    PQuasiQuote _ _ -> []
    PTuple _ items -> concatMap patternBinderNames items
    PUnboxedSum _ _ inner -> patternBinderNames inner
    PList _ items -> concatMap patternBinderNames items
    PCon _ _ pats -> concatMap patternBinderNames pats
    PBuiltinCon _ _ pats -> concatMap patternBinderNames pats
    PInfix lhs _ rhs -> patternBinderNames lhs <> patternBinderNames rhs
    PView _ inner -> patternBinderNames inner
    PAs name inner -> name : patternBinderNames inner
    PStrict inner -> patternBinderNames inner
    PIrrefutable inner -> patternBinderNames inner
    PNegLit _ _ -> []
    PNPlusK _ name _ -> [name]
    PParen inner -> patternBinderNames inner
    PRecord _ fields _ -> concatMap (patternBinderNames . recordFieldValue) fields
    PTypeSig inner _ -> patternBinderNames inner
    PSplice _ -> []
    -- The alternatives of an or-pattern must not bind a term variable.
    POr _ -> []

-- | The variables that the statements of a recursive @do@ group bind, in
-- source order and without repeats. The knot of the group is a tuple of
-- these variables. The type checker and the desugarer both use this order.
recStmtBinderNames :: [DoStmt body] -> [UnqualifiedName]
recStmtBinderNames =
  List.nubBy (\left right -> unqualifiedNameText left == unqualifiedNameText right) . concatMap stmtBinders
  where
    stmtBinders stmt =
      case stmt of
        DoSourceSpan _ inner -> stmtBinders inner
        DoRecKnot _ inner -> stmtBinders inner
        DoBind _ pat _ -> patternBinderNames pat
        DoLetDecls decls -> concatMap declBinders decls
        DoExpr _ _ -> []
        DoRecStmt _ _ stmts -> concatMap stmtBinders stmts
    declBinders decl =
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind name _) -> [name]
        DeclValue (PatternBind _ pat _) -> patternBinderNames pat
        _ -> []

-- | The variables that the statements of one branch of a parallel list
-- comprehension bind, in source order and without repeats. The branch
-- gives a list of tuples of these variables. The type checker and the
-- desugarer both use this order.
compStmtBinderNames :: [CompStmt] -> [UnqualifiedName]
compStmtBinderNames =
  List.nubBy (\left right -> unqualifiedNameText left == unqualifiedNameText right) . concatMap stmtBinders
  where
    stmtBinders stmt =
      case stmt of
        CompSourceSpan _ inner -> stmtBinders inner
        CompGen _ pat _ -> patternBinderNames pat
        CompLetDecls _ decls -> concatMap declBinders decls
        _ -> []
    declBinders decl =
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind name _) -> [name]
        DeclValue (PatternBind _ pat _) -> patternBinderNames pat
        _ -> []

data PatternCheck = PatternCheck
  { pcBindings :: ![(UnqualifiedName, TcType)],
    pcWantedCts :: !WantedConstraints,
    -- | The equalities between a scrutinee type and the result type of its
    -- constructor that no given and no skolem of the patterns can be a part
    -- of. The cast of a scrutinee comes before the match. Thus, the
    -- enclosing scope solves these equalities, outside the implication of
    -- the branch, as in GHC. Then a given of the pattern cannot prove
    -- the equality of its own scrutinee. In @go (TB b) = bi b@ and @go (TV
    -- k) = 1@ with @TV :: String -> T 'Unres@, the equality @t0 ~ T a0@ of
    -- the second equation has the given @a0 ~ 'Unres@. Solved with that
    -- given, @a0@ gets no solution.
    pcScrutineeCts :: ![Ct],
    pcGivenCts :: ![Ct],
    pcSkolems :: ![TyVarId],
    -- | The type variables that pattern signatures bind. They scope over
    -- the patterns that follow and over the body.
    pcTyVars :: ![PatternTyVar],
    pcPatterns :: ![Pattern]
  }
  deriving (Show)

-- | A type variable that a pattern signature binds, as in @(x :: Arr a)@
-- when @a@ is not in scope. Its uses stand for 'ptvType', a meta variable
-- that the signature equality unifies with the type the signature matched.
data PatternTyVar = PatternTyVar
  { ptvTyVar :: !TyVarId,
    ptvType :: !TcType
  }
  deriving (Show)

-- | The patterns of the left operand come before the patterns of the right
-- operand. A given of an earlier pattern can prove the scrutinee equality
-- of a later pattern, thus that equality goes into the branch.
instance Semigroup PatternCheck where
  left <> right =
    PatternCheck
      { pcBindings = pcBindings left <> pcBindings right,
        pcWantedCts = pcWantedCts left <> pcWantedCts right <> (if guarded then simpleWanteds (pcScrutineeCts right) else mempty),
        pcScrutineeCts = pcScrutineeCts left <> (if guarded then [] else pcScrutineeCts right),
        pcGivenCts = pcGivenCts left <> pcGivenCts right,
        pcSkolems = pcSkolems left <> pcSkolems right,
        pcTyVars = pcTyVars left <> pcTyVars right,
        pcPatterns = pcPatterns left <> pcPatterns right
      }
    where
      guarded = patternCheckIsGuarded left

instance Monoid PatternCheck where
  mempty = PatternCheck [] mempty [] [] [] [] []

-- | Whether the patterns have a given or a skolem.
patternCheckIsGuarded :: PatternCheck -> Bool
patternCheckIsGuarded check = not (null (pcGivenCts check) && null (pcSkolems check))

-- | All wanted constraints of the patterns, for a scope that makes no
-- implication for them.
patternWanteds :: PatternCheck -> WantedConstraints
patternWanteds check = simpleWanteds (pcScrutineeCts check) <> pcWantedCts check

checkFunctionPatterns :: Maybe SourceSpan -> [(Pattern, TcType)] -> TcM PatternCheck
checkFunctionPatterns sp arguments = do
  mapM_ (checkFunctionArgument sp) arguments
  checkPatterns sp arguments

checkFunctionArgument :: Maybe SourceSpan -> (Pattern, TcType) -> TcM ()
checkFunctionArgument ambient (pat, ty) = do
  kind <- tcTypeKind ty >>= zonkType
  case runtimeRepFromKind kind of
    -- A representation that is still a meta-variable comes from a
    -- partial-signature wildcard; the checked body fixes it, and
    -- generalization defaults whatever the body leaves open.
    Right (TcMetaTv _) -> pure ()
    Right representation
      | not (isFixedRuntimeRep representation) ->
          emitError
            (patternOwnSpan pat <|> ambient)
            (RepresentationPolymorphicFunctionArgument (functionArgumentName pat) ty)
    _ -> pure ()

functionArgumentName :: Pattern -> Text
functionArgumentName pat =
  case pat of
    PSourceSpan _ inner -> functionArgumentName inner
    PTc _ inner -> functionArgumentName inner
    PVar name -> unqualifiedNameText name
    PParen inner -> functionArgumentName inner
    PAs name _ -> unqualifiedNameText name
    PStrict inner -> functionArgumentName inner
    PIrrefutable inner -> functionArgumentName inner
    PTypeSig inner _ -> functionArgumentName inner
    _ -> "<pattern>"

-- | Check patterns left to right. A view pattern's expression sees the
-- binders of the patterns before it, across a function's arguments and
-- inside one constructor or tuple pattern alike.
checkPatterns :: Maybe SourceSpan -> [(Pattern, TcType)] -> TcM PatternCheck
checkPatterns sp = go mempty
  where
    go done [] = pure done
    go done ((pat, ty) : rest) = do
      check <- withPatternTyVars (pcTyVars done) (withEarlierPatternBindings (pcBindings done) (checkPattern sp pat ty))
      go (done <> check) rest

-- | Bring the binders of the patterns checked so far into scope for the
-- patterns that follow, so a view pattern's expression can name them. A
-- binder that a placeholder already stands for keeps the placeholder, and
-- the module-level binders of a pattern binding are in the environment
-- already.
withEarlierPatternBindings :: [(UnqualifiedName, TcType)] -> TcM a -> TcM a
withEarlierPatternBindings [] action = action
withEarlierPatternBindings ((name, ty) : rest) action =
  case localBinderKey name of
    Nothing -> withEarlierPatternBindings rest action
    Just key -> do
      bound <- lookupTermKey key
      case bound of
        Just _ -> withEarlierPatternBindings rest action
        Nothing -> extendTermEnv key (TcMonoIdBinder ty) (withEarlierPatternBindings rest action)

localBinderKey :: UnqualifiedName -> Maybe Entity
localBinderKey name =
  case resolvedBinderEntity name of
    Just local@EntityLocal {} -> Just local
    _ -> Nothing

checkPattern :: Maybe SourceSpan -> Pattern -> TcType -> TcM PatternCheck
checkPattern sp pat scrutTy
  | isSigmaType scrutTy,
    patternNeedsInstantiation pat = do
      -- A constructor matches a value of the instantiated type, as in GHC.
      -- The annotation gives the type arguments and the evidence that the
      -- desugarer applies the scrutinee to.
      (body, typeArgs, predicates) <- instantiatePatternType scrutTy
      wanted <- mapM (predToCt sp "pattern") predicates
      check <- checkPattern sp pat body
      let annotate = PTc PatternInstantiation . annotatePendingPatternAt sp (pendingAnnotation body typeArgs (map ctEvVar wanted) [])
      pure check {pcWantedCts = simpleWanteds wanted <> pcWantedCts check, pcPatterns = map annotate (pcPatterns check)}
  where
    isSigmaType ty = case ty of
      TcForAllTy {} -> True
      TcQualTy {} -> True
      _ -> False
checkPattern sp pat scrutTy = do
  check <- case literalPatternCheck sp pat scrutTy of
    Just literalCheck -> literalCheck
    Nothing -> checkPatternCore sp pat scrutTy
  pure check {pcPatterns = map (checkedPatternType sp scrutTy) (pcPatterns check)}

-- | Instantiate the outer type variables of a sigma type with fresh meta
-- variables. The result is the body after the first context, the type
-- arguments, and the predicates of that context.
instantiatePatternType :: TcType -> TcM (TcType, [TcType], [Pred])
instantiatePatternType = go []
  where
    go arguments (TcForAllTy binder body) = do
      argument <- freshMetaTvOfKind (tvKind binder)
      go (arguments <> [argument]) (applySubst (Map.singleton (tvUnique binder) argument) body)
    go arguments (TcQualTy predicates body) = pure (body, arguments, predicates)
    go arguments ty = pure (ty, arguments, [])

-- | A variable keeps the constrained value. A constructor uses it.
patternNeedsInstantiation :: Pattern -> Bool
patternNeedsInstantiation pattern' = case pattern' of
  PSourceSpan _ inner -> patternNeedsInstantiation inner
  PTc _ inner -> patternNeedsInstantiation inner
  PParen inner -> patternNeedsInstantiation inner
  PVar {} -> False
  PWildcard -> False
  PAs _ inner -> patternNeedsInstantiation inner
  PIrrefutable inner -> patternNeedsInstantiation inner
  -- A bang forces the value as it is: @f !_ = ..@ for an argument of type
  -- @forall x. C x => x -> x@ needs no @C@ instance.
  PStrict inner -> patternNeedsInstantiation inner
  -- A signature with a polytype, as @\\(k :: forall x. f x -> m x) -> ..@,
  -- matches the polytype of the scrutinee, as in GHC. A monotype signature
  -- matches an instance of it.
  PTypeSig inner ty
    | isSigmaSignature ty -> False
    | otherwise -> patternNeedsInstantiation inner
  _ -> True
  where
    isSigmaSignature ty = case ty of
      TSourceSpan _ inner -> isSigmaSignature inner
      TParen inner -> isSigmaSignature inner
      TForall {} -> True
      TContext {} -> True
      _ -> False

checkPatternWithoutResultType :: Maybe SourceSpan -> Pattern -> TcType -> TcM PatternCheck
checkPatternWithoutResultType sp pat scrutTy =
  case literalPatternCheck sp pat scrutTy of
    Just literalCheck -> literalCheck
    Nothing ->
      case pat of
        PSourceSpan ann inner -> do
          innerCheck <- checkPatternWithoutResultType sp inner scrutTy
          pure innerCheck {pcPatterns = [PSourceSpan ann (checkedPattern innerCheck)]}
        PTc ann inner -> do
          innerCheck <- checkPatternWithoutResultType sp inner scrutTy
          pure innerCheck {pcPatterns = [PTc ann (checkedPattern innerCheck)]}
        PParen inner -> do
          innerCheck <- checkPatternWithoutResultType sp inner scrutTy
          pure innerCheck {pcPatterns = [PParen (checkedPattern innerCheck)]}
        PStrict inner -> do
          innerCheck <- checkPatternWithoutResultType sp inner scrutTy
          pure innerCheck {pcPatterns = [PStrict (checkedPattern innerCheck)]}
        PIrrefutable inner -> do
          innerCheck <- checkPatternWithoutResultType sp inner scrutTy
          pure innerCheck {pcPatterns = [PIrrefutable (checkedPattern innerCheck)]}
        _ -> checkPatternCore sp pat scrutTy

checkedPatternType :: Maybe SourceSpan -> TcType -> Pattern -> Pattern
checkedPatternType sp ty pat
  | patternUsesBinderAnnotation pat = pat
  | not (patternNeedsCheckedType pat) = pat
  | patternHasPendingType pat = pat
  | otherwise = annotatePendingPatternAt (patternOwnSpan pat <|> sp) (pendingAnnotation ty [] [] []) pat

annotatePendingPatternAt :: Maybe SourceSpan -> TcAnnotation -> Pattern -> Pattern
annotatePendingPatternAt Nothing pending = PTc (PatternType (fromTcAnnotation pending))
annotatePendingPatternAt (Just sp) pending = PSourceSpan sp . PTc (PatternType (fromTcAnnotation pending))

patternUsesBinderAnnotation :: Pattern -> Bool
patternUsesBinderAnnotation pat =
  case pat of
    PSourceSpan _ inner -> patternUsesBinderAnnotation inner
    PTc _ inner -> patternUsesBinderAnnotation inner
    PParen inner -> patternUsesBinderAnnotation inner
    PVar {} -> True
    PAs {} -> True
    PStrict inner -> patternUsesBinderAnnotation inner
    PIrrefutable inner -> patternUsesBinderAnnotation inner
    PTypeSig inner _ -> patternUsesBinderAnnotation inner
    _ -> False

patternNeedsCheckedType :: Pattern -> Bool
patternNeedsCheckedType pat =
  case pat of
    PSourceSpan _ inner -> patternNeedsCheckedType inner
    PTc _ inner -> patternNeedsCheckedType inner
    PParen inner -> patternNeedsCheckedType inner
    PLit {} -> False
    PNegLit {} -> False
    PNPlusK {} -> False
    PStrict inner -> patternNeedsCheckedType inner
    PIrrefutable inner -> patternNeedsCheckedType inner
    PTypeSig inner _ -> patternNeedsCheckedType inner
    _ -> True

-- | Whether the information of a pattern wrapper is a type.
patternTcHasType :: PatternTc -> Bool
patternTcHasType item =
  case item of
    PatternType _ -> True
    PatternCast _ -> False
    PatternInstantiation -> False

patternHasPendingType :: Pattern -> Bool
patternHasPendingType pat =
  case pat of
    PSourceSpan _ inner -> patternHasPendingType inner
    PTc info inner -> patternTcHasType info || patternHasPendingType inner
    PParen inner -> patternHasPendingType inner
    PLit _ literal -> literalHasPendingType literal
    PStrict inner -> patternHasPendingType inner
    PIrrefutable inner -> patternHasPendingType inner
    PTypeSig inner _ -> patternHasPendingType inner
    _ -> False

literalHasPendingType :: Literal -> Bool
literalHasPendingType literal =
  case literal of
    LitSourceSpan _ inner -> literalHasPendingType inner
    LitTc _ _ -> True
    _ -> False

patternOwnSpan :: Pattern -> Maybe SourceSpan
patternOwnSpan pat =
  case pat of
    PSourceSpan ann inner -> knownSourceSpan ann <|> patternOwnSpan inner
    PTc _ inner -> patternOwnSpan inner
    PVar name -> knownSourceSpan (unqualifiedNameSourceSpan name)
    PParen inner -> patternOwnSpan inner
    PAs name _ -> knownSourceSpan (unqualifiedNameSourceSpan name)
    PStrict inner -> patternOwnSpan inner
    PIrrefutable inner -> patternOwnSpan inner
    PCon name _ _ -> knownSourceSpan (nameSourceSpan name)
    PInfix _ name _ -> knownSourceSpan (nameSourceSpan name)
    PRecord name _ _ -> knownSourceSpan (nameSourceSpan name)
    PTypeSig inner _ -> patternOwnSpan inner
    PView expr inner -> viewExprSpan expr <|> patternOwnSpan inner
    _ -> Nothing

-- | The span of a view pattern function. The parser gives spans to names
-- and to annotated expressions only.
-- | Whether a pattern is only a variable. Only a variable can have a
-- polytype.
isVariablePattern :: Pattern -> Bool
isVariablePattern pat =
  case pat of
    PVar _ -> True
    PSourceSpan _ inner -> isVariablePattern inner
    PParen inner -> isVariablePattern inner
    _ -> False

-- | Quantify the result type of a view function over the meta variables
-- that the view made and that only the result mentions. The view made a
-- meta variable when it has the level of the view. The argument type and
-- the wanted constraints of the view must not mention it. The environment
-- cannot mention it either: a meta variable of the environment has a
-- lower level, and 'writeMetaTv' moves each meta variable of its solution
-- to that level. For example, in @changed property (property -> new) =
-- ...@, the view unifies the type of the argument @property@ with the
-- view type. Thus the result meta variable gets the level of the type of
-- @property@ and is not free. Each free meta variable becomes a skolem. The result is the polytype and the skolems, or 'Nothing' when
-- no meta variable is free.
generalizeViewResult :: TcType -> TcType -> [Ct] -> TcM (Maybe (TcType, [TyVarId]))
generalizeViewResult argumentTy resultTy wanteds = do
  argument <- zonkType argumentTy
  result <- zonkType resultTy
  predicates <- mapM (zonkPred . ctPred) wanteds
  let fixed = Set.fromList (metaVariables argument <> concatMap predicateMetaVariables predicates)
  free <- filterM (fmap not . isOuterMeta) (List.nub [meta | meta <- metaVariables result, Set.notMember meta fixed])
  if null free
    then pure Nothing
    else do
      skolems <- mapM skolemFor (zip [0 :: Int ..] free)
      mapM_ (\(meta, skolem) -> writeMetaTv meta (TcTyVar skolem)) (zip free skolems)
      body <- zonkType result
      pure (Just (foldr TcForAllTy body skolems, skolems))
  where
    skolemFor (index, meta) = do
      kind <- zonkType =<< readMetaTvKind meta
      freshSkolemTvOfKind (T.pack ("v" <> show index)) kind

viewExprSpan :: Expr -> Maybe SourceSpan
viewExprSpan expr =
  case expr of
    ESourceSpan ann inner -> knownSourceSpan ann <|> viewExprSpan inner
    ETc _ inner -> viewExprSpan inner
    EVar name -> knownSourceSpan (nameSourceSpan name)
    EParen inner -> viewExprSpan inner
    EPragma _ inner -> viewExprSpan inner
    EApp function _ -> viewExprSpan function
    _ -> Nothing

checkPatternCore :: Maybe SourceSpan -> Pattern -> TcType -> TcM PatternCheck
checkPatternCore sp pat scrutTy =
  case pat of
    PVar name ->
      pure (checkedOnly pat) {pcBindings = [(name, scrutTy)]}
    PSourceSpan ann inner -> do
      innerCheck <- checkPattern sp inner scrutTy
      pure innerCheck {pcPatterns = [PSourceSpan ann (checkedPattern innerCheck)]}
    PTc ann inner -> do
      innerCheck <- checkPattern sp inner scrutTy
      pure innerCheck {pcPatterns = [PTc ann (checkedPattern innerCheck)]}
    PParen inner -> do
      innerCheck <- checkPattern sp inner scrutTy
      pure innerCheck {pcPatterns = [PParen (checkedPattern innerCheck)]}
    PWildcard {} -> pure (checkedOnly pat)
    PLit match lit
      | isPrimitiveLiteral lit ->
          abortTc "primitive literal pattern has no primitive type name"
      | otherwise -> do
          maybeLiteralTy <- plainLiteralPatternType lit
          case maybeLiteralTy of
            -- A given equality can make the scrutinee type different from
            -- the literal type, as @Element t@ and @Char@ are with the given
            -- @Element t ~ Char@. The cast lets the desugarer match the
            -- scrutinee at the literal type, as for a constructor pattern.
            Just literalTy -> do
              eqCt <- wantedEq sp scrutTy literalTy
              let castPattern = PTc (PatternCast (pendingCast CastToRight literalTy (ctEvVar eqCt))) (PLit match (checkedLiteral literalTy lit))
              pure (checkedOnly castPattern) {pcWantedCts = simpleWanted eqCt}
            Nothing -> pure (checkedOnly (PLit match (checkedLiteral scrutTy lit)))
    PNegLit _ lit
      | isPrimitiveLiteral lit ->
          abortTc "primitive literal pattern has no primitive type name"
      | otherwise -> pure (checkedOnly pat)
    PAs name inner -> do
      let innerSpan = patternOwnSpan inner <|> sp
      -- A view pattern in the inner pattern can name the alias.
      innerCheck <- withEarlierPatternBindings [(name, scrutTy)] (checkPatternWithoutResultType innerSpan inner scrutTy)
      pure innerCheck {pcBindings = (name, scrutTy) : pcBindings innerCheck, pcPatterns = [PAs name (checkedPattern innerCheck)]}
    PStrict inner -> do
      innerCheck <- checkPattern sp inner scrutTy
      pure innerCheck {pcPatterns = [PStrict (checkedPattern innerCheck)]}
    PTypeSig inner tyAnn -> checkTypeSigPattern sp inner tyAnn scrutTy
    PIrrefutable inner -> do
      innerCheck <- checkPattern sp inner scrutTy
      -- A lazy match takes the existential types of a constructor before
      -- the match is done. GHC rejects it, and so does this check.
      unless (null (pcSkolems innerCheck)) $
        emitError (patternOwnSpan inner <|> sp) (OtherError "an irrefutable pattern cannot match a constructor with existential type variables")
      pure innerCheck {pcPatterns = [PIrrefutable (checkedPattern innerCheck)]}
    PCon name _typeArgs subPats ->
      checkConPattern sp pat name subPats scrutTy
    PInfix lhs op rhs ->
      checkConPattern sp pat op [lhs, rhs] scrutTy
    PRecord name fields wildcard -> do
      when wildcard $
        abortTc ("record wildcard patterns are not supported at " <> show (patternOwnSpan pat <|> sp))
      head' <- lookupRecordHead name
      subPats <- orderRecordFields (patternOwnSpan pat <|> sp) head' fields (\_ _ -> pure PWildcard)
      checkConPattern sp (PCon name [] subPats) name subPats scrutTy
    PList _ items -> checkListPattern sp items scrutTy
    PView viewExpr inner -> do
      let viewSpan = viewExprSpan viewExpr <|> sp
      -- The view is one level deeper. Its new meta variables have that
      -- level (see 'generalizeViewResult').
      (viewExpr', innerTy, eqCt, viewCts, solved, generalized) <- pushTcLevel $ do
        (viewExpr', viewTy, viewCts) <- inferExprAt viewSpan viewExpr
        innerTy <- freshMetaTv
        eqCt <- wantedEq viewSpan viewTy (TcFunTy scrutTy innerTy)
        -- GHC unifies the type of the view function with the scrutinee type
        -- before it checks the inner pattern. Then a constructor pattern
        -- reads its universal arguments from the known result type. Thus, a
        -- GADT constructor gives its equalities in terms of these types, and
        -- not in terms of meta variables that the branch cannot solve. If
        -- the equality is not solved here, it stays a wanted of the pattern.
        --
        -- The unifier comes first, as for the argument of an application.
        -- The solver can rewrite the scrutinee type with the givens before
        -- it binds the meta variables of the view. With the given @s ~ Eval
        -- (IncAt 0 st)@ of @harpie@, the view @uncons@ got the reduced form
        -- of @IncAt 0 st@ for its own @s@. Its constraint @Eval (SlicesOk ds
        -- os ls s) ~ 'True@ then no longer had the form of the given that
        -- proves it. Only an equality that the unifier cannot solve goes to
        -- the solver.
        before <- getTcState
        let viewFunctionTy = TcFunTy scrutTy innerTy
        unified <- unifyTypes viewTy viewFunctionTy
        result <- case unified of
          Right () -> do
            bindEvidence (ctEvVar eqCt) (EvCoercion (Refl viewFunctionTy))
            pure EqSolved
          Left _ -> putTcState before >> solveEquality eqCt
        solved <-
          case result of
            EqSolved -> pure True
            _ -> False <$ putTcState before
        -- A signature has its foralls in prenex form. Thus @unF :: F ->
        -- (forall a. a -> a)@ has the type @forall a. F -> a -> a@, and the
        -- view instantiates @a@. GHC keeps the forall in the result, and a
        -- variable pattern gets the polytype, as the argument of @pattern Q
        -- :: (forall a. a -> a) -> F; pattern Q g <- (unF -> g)@ must. The
        -- two types are the same, because @a@ does not occur in @F@. Thus a
        -- meta variable of the view that only the result mentions becomes a
        -- quantified variable of the result again.
        generalized <-
          if solved && isVariablePattern inner
            then generalizeViewResult scrutTy innerTy (allWantedCts viewCts)
            else pure Nothing
        pure (viewExpr', innerTy, eqCt, viewCts, solved, generalized)
      let innerPatternTy = maybe innerTy fst generalized
      innerCheck <- checkPattern sp inner innerPatternTy
      -- A given equality can be what proves the equality. With the given
      -- @M s ~ m@, the view result @Box (M s)@ gives the inner type @Box m@.
      -- Then FC needs the cast that the proof carries. The annotation is
      -- dropped again when the proof is reflexivity.
      let castViewExpr = annotateFunCast (TcFunTy scrutTy innerTy) (ctEvVar eqCt) viewExpr'
          -- FC applies the view function under the type abstraction:
          -- @g = /\a. unF \@a s@.
          abstractedViewExpr =
            case generalized of
              Nothing -> castViewExpr
              Just (_, skolems) ->
                ETc (ExprAbs (fromTcAnnotation (pendingTypeLambdaAnnotation (foldr TcForAllTy (TcFunTy scrutTy innerTy) skolems) skolems []))) castViewExpr
      pure
        innerCheck
          { pcWantedCts = simpleWanteds [eqCt | not solved] <> viewCts <> pcWantedCts innerCheck,
            pcPatterns = [PView abstractedViewExpr (checkedPattern innerCheck)]
          }
    PTuple flavor items -> checkTuplePattern sp flavor items scrutTy
    -- A prefix tuple constructor, @(,) a b@, checks like the @(a, b)@ form.
    -- The type arguments follow 'PCon', which ignores them.
    PBuiltinCon (BuiltinTuple flavor arity) _typeArgs items
      | length items == arity ->
          checkTuplePattern sp flavor items scrutTy
    PUnboxedSum alternative arity inner -> do
      types <- mapM (const freshMetaTv) [1 .. arity]
      sumType <- unboxedSumType types
      equality <- wantedEq sp scrutTy sumType
      scrutWanted <- solveScrutineeEquality scrutTy equality
      case drop alternative types of
        innerType : _ -> do
          checked <- checkPattern sp inner innerType
          let sumPattern = annotatePendingPatternAt sp (pendingAnnotation sumType [] [] []) (PUnboxedSum alternative arity (checkedPattern checked))
          pure
            checked
              { pcWantedCts = simpleWanteds scrutWanted <> pcWantedCts checked,
                pcPatterns = [PTc (PatternCast (pendingCast CastToRight sumType (ctEvVar equality))) sumPattern]
              }
        [] -> abortTc "invalid unboxed sum alternative"
    _ -> pure (checkedOnly pat)

-- | A pattern signature, @(ptr :: Ptr Word32)@. The signature is elaborated
-- in the enclosing scoped type variables and the sub-pattern is checked
-- against it, so the binders the sub-pattern introduces get the type the
-- signature gives them. A wanted equality ties the signature to the
-- scrutinee.
--
-- A type variable of the signature that is not in scope is bound here, as
-- in GHC: it stands for the type the signature matches, and it scopes over
-- the patterns that follow and over the body. With @replace (needle ::
-- Arr a) = ...@ under a signature without @forall@, the @a@ of a
-- where-bound signature is this @a@, and the equality with the argument
-- type makes it the @a@ of the outer signature.
--
-- The equality is solved at the pattern if it can be, as GHC unifies a
-- pattern signature at the pattern. Otherwise a GADT match in the body or
-- in the inner pattern can solve a meta variable from its own givens, and
-- the equality then fails outside that match. In sbv, the lambda pattern
-- @(SBVsCons as a :: SBVs (as :> a))@ is an example.
checkTypeSigPattern :: Maybe SourceSpan -> Pattern -> Type -> TcType -> TcM PatternCheck
checkTypeSigPattern sp inner tyAnn scrutTy = do
  scoped <- getScopedTyVars
  boundTyVars <- mapM bindPatternTyVar (filter (`Map.notMember` scoped) (freeTypeVars tyAnn))
  withPatternTyVars boundTyVars $ do
    scoped' <- getScopedTyVars
    -- The signature has the kind of the scrutinee. An unlifted field, as
    -- the @Proxy# s@ of @P (_ :: Proxy# t) x@, is not of kind 'Type'.
    scrutKind <- tcTypeKind =<< zonkType scrutTy
    sigTy <- checkSurfaceType scoped' tyAnn scrutKind
    knownScrutTy <- zonkType scrutTy
    if isPolyType knownScrutTy && not (isPolyType sigTy)
      then instantiatingSigPattern boundTyVars knownScrutTy sigTy
      else equalSigPattern boundTyVars sigTy
  where
    -- A polymorphic scrutinee, as a lambda parameter of a higher-rank
    -- type, can match a signature that instantiates it, as in GHC. The
    -- pattern @(_ :: N m Term)@ matches a value of the type @forall b. D
    -- b => N m b@. The pattern becomes the view pattern @(\v -> v) -> (p ::
    -- N m Term)@, and the view function is checked against the type
    -- @(forall b. D b => N m b) -> N m Term@, which instantiates the
    -- polytype.
    instantiatingSigPattern boundTyVars knownScrutTy sigTy = do
      local <- synthesizedRecordLocal "$sig"
      -- The view has the span of the signature pattern, so that its
      -- type information has a place in the source.
      let viewSpan = patternOwnSpan inner <|> sp
          binder = local {unqualifiedNameSourceSpan = fromMaybe noSourceSpan viewSpan}
          atViewSpan wrap node = maybe node (`wrap` node) viewSpan
          view =
            atViewSpan ESourceSpan $
              ELambdaPats Nothing [atViewSpan PSourceSpan (PVar binder)] (atViewSpan ESourceSpan (EVar (qualifyName Nothing binder)))
      (view', _, viewCts) <- checkExpr (TcFunTy knownScrutTy sigTy) view
      innerCheck <- checkPattern sp inner sigTy
      pure
        innerCheck
          { pcWantedCts = viewCts <> pcWantedCts innerCheck,
            pcTyVars = boundTyVars <> pcTyVars innerCheck,
            pcPatterns = [PView view' (PTypeSig (checkedPattern innerCheck) tyAnn)]
          }
    equalSigPattern boundTyVars sigTy = do
      eqCt <- wantedEq sp scrutTy sigTy
      before <- getTcState
      result <- solveEquality eqCt
      solved <-
        case result of
          EqSolved -> pure True
          _ -> False <$ putTcState before
      -- A given can make the two types differ after the solution. In
      -- @Right (a :: x)@ with the scrutinee type @r .! l@ and the given @r
      -- .! l ~ t@, the signature binds @x@ to @t@. The binder then needs a
      -- cast, and the view pattern of 'instantiatingSigPattern' supplies
      -- it, as the coercion of the signature pattern does in GHC.
      --
      -- An equality with no solution here can also get its proof from a
      -- given. In @go (SC (p :: Shape xs)) (S (s :: NS f xs))@, the two
      -- matches give @x : xs ~ x1 : xs1@, and the type of the field of @S@
      -- is @NS f xs1@.
      knownScrutTy <- zonkType scrutTy
      knownSigTy <- zonkType sigTy
      -- Two polytypes can differ only in the names of their binders, so
      -- the test applies to monotypes only.
      if not (isPolyType knownScrutTy) && not (isPolyType knownSigTy) && not (solved && sameType knownScrutTy knownSigTy)
        then instantiatingSigPattern boundTyVars knownScrutTy knownSigTy
        else do
          innerCheck <- checkPattern sp inner sigTy
          pure
            innerCheck
              { pcWantedCts = simpleWanteds [eqCt | not solved] <> pcWantedCts innerCheck,
                pcTyVars = boundTyVars <> pcTyVars innerCheck,
                pcPatterns = [PTypeSig (checkedPattern innerCheck) tyAnn]
              }

-- | A fresh type variable for a pattern signature to bind, and the meta
-- variable it stands for.
bindPatternTyVar :: Text -> TcM PatternTyVar
bindPatternTyVar name = do
  kind <- freshKindMeta
  ty <- freshMetaTvOfKind kind
  unique <- freshUnique
  pure PatternTyVar {ptvTyVar = mkTyVarId name unique kind, ptvType = ty}

-- | Bring the type variables that pattern signatures bound into scope.
withPatternTyVars :: [PatternTyVar] -> TcM a -> TcM a
withPatternTyVars [] action = action
withPatternTyVars tyVars action =
  withScopedTyVars scope (withTyVarTypes bound action)
  where
    scope = Map.fromList [(tvName tyVar, (tyVar, tvKind tyVar)) | PatternTyVar tyVar _ <- tyVars]
    bound = Map.fromList [(tvUnique tyVar, ty) | PatternTyVar tyVar ty <- tyVars]

checkTuplePattern :: Maybe SourceSpan -> TupleFlavor -> [Pattern] -> TcType -> TcM PatternCheck
checkTuplePattern sp flavor items scrutTy = do
  let arity = length items
  wired <- wiredTupleTyCon flavor arity
  -- The wiring gives the full identity of the tuple type constructor.
  -- A bare name lookup can find a different constructor with the same name.
  tupleTyCon <- registeredWiredTyCon wired
  -- A constructor pattern of a GADT reads the type indices from its
  -- scrutinee type. With a fresh meta variable, an index is a new meta
  -- variable that nothing solves. Thus, a known tuple type gives its
  -- element types to all items. The tuple equality is then reflexive. If
  -- an item got a fresh meta variable, the tuple equality could need a
  -- given of the constructor pattern, but the cast of the tuple pattern is
  -- outside the scope of that given.
  --
  -- A tuple without a constructor pattern also takes the known element
  -- types. Under the given @a ~ b@, the solver can solve the equality
  -- @(Info a, Info b) ~ (t1, t2)@ through the given, with @t2 := Info a@.
  -- The alternative @(Defined x, Defined y)@ of the same case has the
  -- element types @(Info a, Info b)@. The two alternatives then cast the
  -- scrutinee to two different types.
  knownScrutTy <- zonkType scrutTy
  elemTys <- case knownScrutTy of
    TcTyCon scrutTyCon arguments
      | scrutTyCon == tupleTyCon,
        length arguments == arity ->
          pure arguments
    _ -> mapM (const freshMetaTv) items
  let tupleTy = TcTyCon tupleTyCon elemTys
  eqCt <- wantedEq sp scrutTy tupleTy
  itemChecks <- checkPatterns sp (zip items elemTys)
  let tuplePattern = annotatePendingPatternAt sp (pendingAnnotation tupleTy [] [] []) (PTuple flavor (pcPatterns itemChecks))
      castPattern = PTc (PatternCast (pendingCast CastToRight tupleTy (ctEvVar eqCt))) tuplePattern
  pure itemChecks {pcWantedCts = simpleWanted eqCt <> pcWantedCts itemChecks, pcPatterns = [castPattern]}

checkedOnly :: Pattern -> PatternCheck
checkedOnly pat = mempty {pcPatterns = [pat]}

checkedLiteral :: TcType -> Literal -> Literal
checkedLiteral = LitTc

-- | Check a list pattern. A given equality can make the scrutinee type
-- different from the list type, as @X c@ and @[Int]@ are with the given @c ~
-- 'Rn@ and the instance @X 'Rn = [Int]@. The cast lets the desugarer match
-- the scrutinee at the list type, as for a constructor pattern.
checkListPattern :: Maybe SourceSpan -> [Pattern] -> TcType -> TcM PatternCheck
checkListPattern sp items scrutTy = do
  (check, listTy, evidence) <- checkListItems sp items scrutTy
  let listPattern = annotatePendingPatternAt sp (pendingAnnotation listTy [] [] []) (checkedPattern check)
  pure check {pcPatterns = [PTc (PatternCast (pendingCast CastToRight listTy evidence)) listPattern]}

-- | Check the items of a list pattern. The result has the list pattern
-- without a cast, the list type, and the evidence variable of the equality
-- of the scrutinee type and the list type.
checkListItems :: Maybe SourceSpan -> [Pattern] -> TcType -> TcM (PatternCheck, TcType, EvVar)
checkListItems sp items scrutTy =
  case items of
    [] -> do
      (nilCon, scheme) <- listConstructorScheme tcWiringNilDataCon
      (nilTy, _typeArgs, predicates, skolems) <- instantiateConstructorPattern scrutTy scheme
      scrutCt <- wantedEq sp scrutTy nilTy
      scrutWanted <- solveScrutineeEquality scrutTy scrutCt
      predicateGivens <- mapM (constructorGiven sp (tyConName nilCon)) predicates
      pure
        ( mempty
            { pcWantedCts = simpleWanteds scrutWanted,
              pcGivenCts = predicateGivens,
              pcSkolems = skolems,
              pcPatterns = [PList Nothing []]
            },
          nilTy,
          ctEvVar scrutCt
        )
    item : rest -> do
      (consCon, scheme) <- listConstructorScheme tcWiringConsDataCon
      (consTy, _typeArgs, predicates, skolems) <- instantiateConstructorPattern scrutTy scheme
      (argumentTypes, resultTy) <- splitConTy 2 consTy
      case argumentTypes of
        [itemTy, tailTy] -> do
          scrutCt <- wantedEq sp scrutTy resultTy
          scrutWanted <- solveScrutineeEquality scrutTy scrutCt
          itemCheck <- checkPattern sp item itemTy
          (tailCheck, _, _) <- withEarlierPatternBindings (pcBindings itemCheck) (checkListItems sp rest tailTy)
          predicateGivens <- mapM (constructorGiven sp (tyConName consCon)) predicates
          let nestedCheck = itemCheck <> tailCheck
              checkedTailItems = case checkedPattern tailCheck of
                PList _ patterns -> patterns
                _ -> rest
              checkedItems = checkedPattern itemCheck : checkedTailItems
          pure
            ( nestedCheck
                { pcWantedCts = simpleWanteds scrutWanted <> pcWantedCts nestedCheck,
                  pcGivenCts = predicateGivens <> pcGivenCts nestedCheck,
                  pcSkolems = skolems <> pcSkolems nestedCheck,
                  pcPatterns = [PList Nothing checkedItems]
                },
              resultTy,
              ctEvVar scrutCt
            )
        _ -> abortTc "the wired list cons constructor has an invalid arity"

-- | The identity and the checked scheme of one wired list constructor.
listConstructorScheme :: (TcWiring -> TyCon) -> TcM (TyCon, TypeScheme)
listConstructorScheme select = do
  wired <- wiredTyConIdentity select
  maybeBinder <- lookupWiredTerm wired
  let name = tyConName wired
  case maybeBinder of
    Just (TcIdBinder scheme _) -> pure (wired, scheme)
    Just TcMonoIdBinder {} -> abortTc ("the wired list constructor is monomorphic: " <> T.unpack name)
    Nothing -> abortTc ("the wired list constructor is missing: " <> T.unpack name)

checkedPattern :: PatternCheck -> Pattern
checkedPattern check =
  case pcPatterns check of
    [pat] -> pat
    _ -> error "checkedPattern: expected exactly one checked pattern"

-- | The type of a plain character or string literal pattern.
--
-- A string pattern without OverloadedStrings has the type [Char]. The scrutinee
-- must get this type also when the function has no signature.
plainLiteralPatternType :: Literal -> TcM (Maybe TcType)
plainLiteralPatternType literal =
  case peelLiteralSourceSpan literal of
    LitChar {} -> Just <$> charType
    LitString {} -> Just <$> stringType
    _ -> pure Nothing

-- | The check of a pattern whose match uses names from the resolver.
--
-- An overloaded literal pattern, an n+k pattern, and a list pattern under
-- OverloadedLists use syntax terms. A primitive literal pattern uses its
-- primitive type.
literalPatternCheck :: Maybe SourceSpan -> Pattern -> TcType -> Maybe (TcM PatternCheck)
literalPatternCheck sp pat scrutTy =
  case peelPatternSourceSpan pat of
    PNPlusK match name _ -> Just (checkNPlusKPattern sp pat match name scrutTy)
    PList (Just match) items -> Just (checkOverloadedListPattern sp pat match items scrutTy)
    PLit match _ -> literalCheck False match
    PNegLit match _ -> literalCheck True match
    _ -> Nothing
  where
    literalCheck isNegative match =
      case match of
        LiteralMatchFixed -> Nothing
        LiteralMatchPrimitive typeName -> Just (checkPrimitiveLiteralPattern sp pat typeName scrutTy)
        LiteralMatchOverloaded overloaded -> Just (checkOverloadedLiteralPattern sp pat overloaded isNegative scrutTy)

isPrimitiveLiteral :: Literal -> Bool
isPrimitiveLiteral lit =
  case peelLiteralSourceSpan lit of
    LitInt _ numericType _ -> numericType /= TInteger
    LitFloat _ floatType _ -> floatType /= TFractional
    LitCharHash {} -> True
    LitStringHash {} -> True
    _ -> False

-- | Check a primitive literal pattern against the scrutinee type.
--
-- The resolver gives the pattern the name of the primitive type of the
-- literal. The pattern type is that primitive type, so the scrutinee must
-- equal it.
checkPrimitiveLiteralPattern :: Maybe SourceSpan -> Pattern -> Name -> TcType -> TcM PatternCheck
checkPrimitiveLiteralPattern sp pat typeName scrutTy = do
  resolution <- requiredMatchResolution typeName
  maybeInfo <- lookupResolvedTypeSyntax resolution
  info <-
    maybe
      (abortTc ("resolved primitive literal type missing from type environment: " <> show (resolutionTarget resolution)))
      pure
      maybeInfo
  let literalTy = TcTyCon (tciTyCon info) []
  eqCt <- wantedEq sp scrutTy literalTy
  pure (checkedOnly (checkedLiteralPattern scrutTy pat)) {pcWantedCts = simpleWanted eqCt}

-- | The type of a type name that the resolver gives a pattern, such as the
-- Integer type of an overloaded integer pattern.
--
-- The result is 'Nothing' when the resolver gives no type name.
matchTypeName :: Maybe Name -> TcM (Maybe TcType)
matchTypeName maybeName =
  case maybeName >>= nameResolution >>= resolvedOf of
    Just resolution -> fmap (\info -> TcTyCon (tciTyCon info) []) <$> lookupResolvedTypeSyntax resolution
    Nothing -> pure Nothing

-- | Attach the checked type to the literal inside a literal pattern.
checkedLiteralPattern :: TcType -> Pattern -> Pattern
checkedLiteralPattern ty pat =
  case pat of
    PSourceSpan ann inner -> PSourceSpan ann (checkedLiteralPattern ty inner)
    PTc ann inner -> PTc ann (checkedLiteralPattern ty inner)
    PParen inner -> PParen (checkedLiteralPattern ty inner)
    PStrict inner -> PStrict (checkedLiteralPattern ty inner)
    PIrrefutable inner -> PIrrefutable (checkedLiteralPattern ty inner)
    PLit match lit -> PLit match (checkedLiteral ty lit)
    PNegLit match lit -> PNegLit match (checkedLiteral ty lit)
    _ -> pat

-- | Check a literal pattern that a class method converts and equality tests.
--
-- The resolver can give the type of the literal before the conversion. The
-- argument type of the conversion method must then equal it.
checkOverloadedLiteralPattern :: Maybe SourceSpan -> Pattern -> OverloadedLiteralMatch -> Bool -> TcType -> TcM PatternCheck
checkOverloadedLiteralPattern sp pat match isNegative scrutTy = do
  literalTy <- matchTypeName (overloadedLiteralType match)
  let conversion = overloadedLiteralConversion match
  (conversion', conversionCts) <-
    checkPatternMethodWithExpected sp conversion $ \case
      TcFunTy argumentTy _ -> pure (scrutTy, TcFunTy (fromMaybe argumentTy literalTy) scrutTy)
      _ -> abortTc (T.unpack (nameText conversion) <> " does not have a function type")
  negateCheck <-
    case overloadedLiteralNegate match of
      Just negation | isNegative -> Just <$> checkPatternMethod sp negation scrutTy (TcFunTy scrutTy scrutTy)
      Just _ -> abortTc "a literal pattern that is not negated has a negate name"
      Nothing
        | isNegative -> abortTc "a negated literal pattern has no negate name"
        | otherwise -> pure Nothing
  (equality', eqCts) <-
    checkPatternMethodWithExpected sp (overloadedLiteralEquality match) $ \case
      TcFunTy _ (TcFunTy _ boolTy) ->
        let expectedTy = TcFunTy scrutTy (TcFunTy scrutTy boolTy)
         in pure (expectedTy, expectedTy)
      _ -> abortTc "== does not have a binary function type"
  let match' =
        match
          { overloadedLiteralConversion = conversion',
            overloadedLiteralNegate = fst <$> negateCheck,
            overloadedLiteralEquality = equality'
          }
      pat' = mapPatternBase (setLiteralMatch (LiteralMatchOverloaded match')) pat
      negateCts = maybe [] snd negateCheck
  pure
    PatternCheck
      { pcBindings = [],
        pcWantedCts = simpleWanteds (conversionCts <> negateCts <> eqCts),
        pcScrutineeCts = [],
        pcGivenCts = [],
        pcSkolems = [],
        pcTyVars = [],
        pcPatterns = [pat']
      }
  where
    setLiteralMatch match' base =
      case base of
        PLit _ literal -> PLit match' literal
        PNegLit _ literal -> PNegLit match' literal
        _ -> base

-- | Check a list pattern under OverloadedLists. As in GHC, the pattern
-- @[p1, ..., pn]@ applies @toList@ to the scrutinee and matches the list
-- pattern against the result. The @toList@ name gets the type from the
-- scrutinee type to the type of the list.
checkOverloadedListPattern :: Maybe SourceSpan -> Pattern -> ListMatch -> [Pattern] -> TcType -> TcM PatternCheck
checkOverloadedListPattern sp pat match items scrutTy = do
  listTy <- freshMetaTv
  let methodTy = TcFunTy scrutTy listTy
  (toList', methodCts) <- checkPatternMethod sp (listMatchToList match) methodTy methodTy
  (listCheck, _, _) <- checkListItems sp items listTy
  let checkedItems = case checkedPattern listCheck of
        PList _ patterns -> patterns
        _ -> items
      pat' = mapPatternBase (const (PList (Just match {listMatchToList = toList'}) checkedItems)) pat
  pure listCheck {pcWantedCts = simpleWanteds methodCts <> pcWantedCts listCheck, pcPatterns = [pat']}

-- | Check an n+k pattern.
--
-- The Haskell 98 Report gives the match of @n+k@ against @v@ as the test
-- @v >= fromInteger k@, and then @n@ binds to @v - fromInteger k@. Thus the
-- three methods have the scrutinee type, and @n@ has the scrutinee type.
-- GHC also wants an @Integral@ instance. The built-in scope has no
-- @Integral@ class, so this check does not want it.
checkNPlusKPattern :: Maybe SourceSpan -> Pattern -> NPlusKMatch -> UnqualifiedName -> TcType -> TcM PatternCheck
checkNPlusKPattern sp pat match name scrutTy = do
  integerTy <- matchTypeName (nPlusKType match)
  (conversion', conversionCts) <-
    checkPatternMethodWithExpected sp (nPlusKFromInteger match) $ \case
      TcFunTy argumentTy _ -> pure (scrutTy, TcFunTy (fromMaybe argumentTy integerTy) scrutTy)
      _ -> abortTc "fromInteger does not have a function type"
  (comparison', compCts) <-
    checkPatternMethodWithExpected sp (nPlusKGreaterEqual match) $ \case
      TcFunTy _ (TcFunTy _ boolTy) ->
        let expectedTy = TcFunTy scrutTy (TcFunTy scrutTy boolTy)
         in pure (expectedTy, expectedTy)
      _ -> abortTc ">= does not have a binary function type"
  let minusTy = TcFunTy scrutTy (TcFunTy scrutTy scrutTy)
  (minus', minusCts) <- checkPatternMethod sp (nPlusKMinus match) minusTy minusTy
  let match' = match {nPlusKFromInteger = conversion', nPlusKGreaterEqual = comparison', nPlusKMinus = minus'}
      pat' = mapPatternBase (setMatch match') pat
  pure
    PatternCheck
      { pcBindings = [(name, scrutTy)],
        pcWantedCts = simpleWanteds (conversionCts <> compCts <> minusCts),
        pcScrutineeCts = [],
        pcGivenCts = [],
        pcSkolems = [],
        pcTyVars = [],
        pcPatterns = [pat']
      }
  where
    setMatch match' base =
      case base of
        PNPlusK _ binder literal -> PNPlusK match' binder literal
        _ -> base

-- | Change the node below the annotation wrappers of a pattern.
mapPatternBase :: (Pattern -> Pattern) -> Pattern -> Pattern
mapPatternBase f pat =
  case pat of
    PSourceSpan ann inner -> PSourceSpan ann (mapPatternBase f inner)
    PTc info inner -> PTc info (mapPatternBase f inner)
    _ -> f pat

-- | Check a syntax term that the match of a pattern uses. The result is
-- the name with its checked type and the cast onto the expected type. A
-- given equality can be what makes the method fit the scrutinee.
checkPatternMethod :: Maybe SourceSpan -> Name -> TcType -> TcType -> TcM (Name, [Ct])
checkPatternMethod sp name annotationTy expectedTy =
  checkPatternMethodWithExpected sp name (const (pure (annotationTy, expectedTy)))

checkPatternMethodWithExpected :: Maybe SourceSpan -> Name -> (TcType -> TcM (TcType, TcType)) -> TcM (Name, [Ct])
checkPatternMethodWithExpected sp name expectedTypes = do
  let displayName = nameText name
  resolution <- requiredMatchResolution name
  (actualTy, typeArgs, methodCts) <- inferResolvedPatternMethod sp displayName resolution
  (annotationTy, expectedTy) <- expectedTypes actualTy
  methodEq <- wantedMethodEq sp displayName actualTy expectedTy
  let pending = pendingAnnotation annotationTy typeArgs (map ctEvVar methodCts) []
  pure (addNameTc (fromTcAnnotation pending) (addNameCast expectedTy (ctEvVar methodEq) name), methodCts <> [methodEq])

wantedMethodEq :: Maybe SourceSpan -> Text -> TcType -> TcType -> TcM Ct
wantedMethodEq sp method actual expected = do
  ev <- freshEvVar
  pure $
    mkWantedEqCt
      TypeTrace
        { typeTraceType = actual,
          typeTraceRole = ActualType,
          typeTraceOrigin = ConstraintTypeOrigin (OccurrenceOf method)
        }
      TypeTrace
        { typeTraceType = expected,
          typeTraceRole = ExpectedType,
          typeTraceOrigin = ConstraintTypeOrigin (LitOrigin sp)
        }
      ev
      (LitOrigin sp)
      sp

inferResolvedPatternMethod :: Maybe SourceSpan -> Text -> Resolved -> TcM (TcType, [TcType], [Ct])
inferResolvedPatternMethod sp displayName resolution = do
  mBinder <- lookupResolvedTerm displayName (resolutionTarget resolution)
  case mBinder of
    Just (TcIdBinder scheme _) -> do
      inst <- instantiateWithArgs scheme
      cts <- mapM (predToCt sp displayName) (instPreds inst)
      pure (instType inst, instTypeArgs inst, cts)
    Just (TcMonoIdBinder ty) ->
      pure (ty, [], [])
    Nothing ->
      abortTc ("resolved " <> T.unpack displayName <> " missing from type environment: " <> show (resolutionTarget resolution))

predToCt :: Maybe SourceSpan -> Text -> Pred -> TcM Ct
predToCt sp name pred' = do
  ev <- freshEvVar
  pure (mkWantedCt pred' ev (OccurrenceOf name) sp)

-- | The resolution of a name that the resolver gives the match of a pattern.
requiredMatchResolution :: Name -> TcM Resolved
requiredMatchResolution name =
  case nameResolution name >>= resolvedOf of
    Just resolution -> pure resolution
    Nothing -> do
      let message = "unresolved name in the match of a pattern: " <> T.unpack (nameText name)
      emitError Nothing (OtherError message)
      abortTc message

annotatePatternBindings :: [(UnqualifiedName, TcType)] -> Pattern -> Pattern
annotatePatternBindings bindings = mapPatternBinderNames (annotateBinderName bindings)

-- | Replace the pending annotation of the named binders of a pattern. A
-- top-level pattern binding uses this to record, on each binder, the type
-- variables its selector abstracts and the type arguments that instantiate
-- the shared right-hand side.
reannotatePatternBinders :: [(Text, TcAnnotation)] -> Pattern -> Pattern
reannotatePatternBinders pendings = mapPatternBinderNames replaceBinderAnnotation
  where
    replaceBinderAnnotation name =
      case lookup (unqualifiedNameText name) pendings of
        Nothing -> name
        Just pending -> name {unqualifiedNameTc = Just (fromTcAnnotation pending)}

-- | Apply a function to every named binder of a pattern.
mapPatternBinderNames :: (UnqualifiedName -> UnqualifiedName) -> Pattern -> Pattern
mapPatternBinderNames annotateBinder = mapPatternBinders annotateBinder (PVar . annotateBinder)

-- | Apply a function to every named binder of a pattern, with a separate
-- function that replaces each variable pattern.
mapPatternBinders :: (UnqualifiedName -> UnqualifiedName) -> (UnqualifiedName -> Pattern) -> Pattern -> Pattern
mapPatternBinders annotateBinder replaceVar =
  go
  where
    go pat =
      case pat of
        PSourceSpan ann inner -> PSourceSpan ann (go inner)
        PTc ann inner -> PTc ann (go inner)
        PVar name -> replaceVar name
        PNPlusK match name literal -> PNPlusK match (annotateBinder name) literal
        PParen inner -> PParen (go inner)
        PAs name inner -> PAs (annotateBinder name) (go inner)
        PStrict inner -> PStrict (go inner)
        PIrrefutable inner -> PIrrefutable (go inner)
        PList match items -> PList match (map go items)
        PTuple flavor items -> PTuple flavor (map go items)
        PUnboxedSum alt arity inner -> PUnboxedSum alt arity (go inner)
        PInfix lhs op rhs -> PInfix (go lhs) op (go rhs)
        PView expr inner -> PView expr (go inner)
        PCon name typeArgs subPats -> PCon name typeArgs (map go subPats)
        PRecord name fields wildcard -> PRecord name (map annotateRecordField fields) wildcard
        PTypeSig inner type' -> PTypeSig (go inner) type'
        PSplice expr -> PSplice expr
        _ -> pat

    annotateRecordField :: RecordField Pattern -> RecordField Pattern
    annotateRecordField field =
      field {recordFieldValue = go (recordFieldValue field)}

-- | Cast the value of each named variable pattern to the type that its
-- equality proves. The variable then has that type.
castPatternBinders :: [(UnqualifiedName, (TcType, EvVar))] -> Pattern -> Pattern
castPatternBinders casts = mapPatternBinders id castVar
  where
    castVar name =
      case lookup name casts of
        Nothing -> PVar name
        Just (target, evidence) -> PTc (PatternCast (pendingCast CastToRight target evidence)) (PVar name)

annotateBinderName :: [(UnqualifiedName, TcType)] -> UnqualifiedName -> UnqualifiedName
annotateBinderName bindings name =
  case lookup name bindings of
    Nothing -> name
    Just ty
      | isJust (unqualifiedNameTc name) -> name
      | otherwise -> name {unqualifiedNameTc = Just (fromTcAnnotation (pendingAnnotation ty [] [] []))}

checkConPattern :: Maybe SourceSpan -> Pattern -> Name -> [Pattern] -> TcType -> TcM PatternCheck
checkConPattern sp originalPat conSyntax subPats scrutTy = do
  let conName = patternNameText conSyntax
  target <- resolvedTermTarget conSyntax
  mBinder <- lookupResolvedTerm conName target
  mPatSyn <- lookupPatSynTarget target
  case mBinder of
    Just (TcIdBinder _ _)
      | Just info <- mPatSyn ->
          checkPatSynPattern sp originalPat conName info (psiScheme info) subPats scrutTy
    Just (TcIdBinder scheme _) -> do
      (conTy, typeArgs, predicates, skolems) <- instantiateConstructorPattern scrutTy scheme
      let ForAll schemeTyVars _ schemeBody = scheme
      -- A GADT constructor can have other visible binders than the
      -- specified binders of its scheme: the variables of its signature in
      -- the written order. In @ZIdx \@name@ with @ZIdx :: KnownSymbol s =>
      -- Index ('(s, r) ': rs) r@, the name @name@ is @s@ (keiki).
      visible <- constructorVisibleTyVars target schemeBody
      -- A type abstraction, as the @\@a@ of @RL \@a f b x@, is not a field.
      -- The pattern of a required type argument, as the @t@ of @MkW t x@
      -- with @MkW :: forall a -> a -> W a@, is also not a field.
      let (typeBinders, argumentSubPats) = splitTypeBinderPatterns subPats
          requiredIndexes = [(slot, index) | (index, tyVar) <- zip [0 :: Int ..] (fromMaybe (typeSchemeSpecified scheme) visible), Just slot <- [tvRequiredSlot tyVar]]
          requiredSubPats = [(index, pattern') | (slot, pattern') <- zip [0 :: Int ..] argumentSubPats, Just index <- [lookup slot requiredIndexes]]
          valueSubPats = [pattern' | (slot, pattern') <- zip [0 :: Int ..] argumentSubPats, isNothing (lookup slot requiredIndexes)]
          fieldCount = constructorFieldCount conTy
          patternCount = length valueSubPats
          counted count noun = show count <> " " <> noun <> (if count == 1 then "" else "s")
      when (patternCount /= fieldCount) $
        emitError
          (patternOwnSpan originalPat <|> sp)
          (OtherError ("the constructor " <> T.unpack conName <> " has " <> counted fieldCount "field" <> ", but the pattern gives " <> counted patternCount "argument"))
      -- The split takes all fields, also when the pattern gives too few
      -- arguments. Thus the result type is never a function type, and the
      -- count error causes no second error about the scrutinee type.
      (argTys, conResTy) <- splitConTy (max fieldCount patternCount) conTy
      scrutCt <- wantedEq sp scrutTy conResTy
      scrutWanted <- solveScrutineeEquality scrutTy scrutCt
      let Scheme inferred _ _ _ = scheme
          explicitTypeArguments = patternTypeArguments originalPat
      let argumentOf = Map.fromList (zip (map tvUnique schemeTyVars) typeArgs)
          specifiedTypes = case visible of
            Just visibleTyVars | length schemeTyVars == length typeArgs -> mapMaybe ((`Map.lookup` argumentOf) . tvUnique) visibleTyVars
            _ -> drop (length inferred) typeArgs
      (argumentTyVars, typeArgCts) <- checkConTypeArguments sp conName explicitTypeArguments specifiedTypes
      binderTyVars <- bindConTypeBinders sp conName typeBinders (drop (length explicitTypeArguments) specifiedTypes)
      requiredTyVars <- bindRequiredTypePatterns sp conName requiredSubPats specifiedTypes
      let boundTyVars = argumentTyVars <> binderTyVars <> requiredTyVars
      subCheck <- withPatternTyVars boundTyVars (checkPatterns sp (zip valueSubPats argTys))
      predicateGivens <- mapM (constructorGiven sp conName) predicates
      -- The annotation carries the constructor's result type, not the
      -- scrutinee's: the desugarer reads the type arguments of a newtype
      -- coercion from it, and a scrutinee type may be an unreduced type
      -- family application (@MutableGen (STGen g) (ST s)@) whose arguments
      -- are not the newtype's.
      let rebuiltPattern = replaceConstructorSubpatterns originalPat (pcPatterns subCheck)
          annotatedPattern
            | null predicateGivens && null skolems =
                annotatePendingPatternAt (patternOwnSpan originalPat <|> sp) (pendingAnnotation conResTy [] [] []) rebuiltPattern
            | otherwise =
                annotatePendingPatternAt
                  (patternOwnSpan originalPat <|> sp)
                  ( (pendingAnnotation conTy typeArgs (map ctEvVar predicateGivens) [])
                      { tcAnnTypeBinders = skolems
                      }
                  )
                  rebuiltPattern
      -- The givens and the skolems of this constructor are in scope for
      -- the patterns of its fields.
      let guarded = not (null predicateGivens && null skolems)
      pure
        subCheck
          { pcWantedCts = simpleWanteds typeArgCts <> pcWantedCts subCheck <> (if guarded then simpleWanteds (pcScrutineeCts subCheck) else mempty),
            pcScrutineeCts = scrutWanted <> (if guarded then [] else pcScrutineeCts subCheck),
            pcGivenCts = predicateGivens <> pcGivenCts subCheck,
            pcSkolems = skolems <> pcSkolems subCheck,
            pcTyVars = boundTyVars <> pcTyVars subCheck,
            pcPatterns = [PTc (PatternCast (pendingCast CastToRight conResTy (ctEvVar scrutCt))) annotatedPattern]
          }
    Just other ->
      abortTc ("resolved constructor is not an identifier binder: " <> show conName <> " resolved as " <> show target <> " with binder " <> show other)
    Nothing ->
      abortTc ("resolved constructor missing from type environment: " <> show conName <> " resolved as " <> show target)

-- | Solve the equality of a scrutinee type and the type that a pattern
-- matches. The result is the equality if it stays a wanted of the pattern.
--
-- The cast of the scrutinee to the constructor's result type comes
-- before the match, thus its proof must not use the givens of the
-- pattern. A scrutinee type with a type family application, as
-- @SymExpr B ('FloatTy p)@ in an instance method, reduces to the
-- result type. Solved in the branch, the proof can use the given
-- @'FloatTy p ~ 'FloatTy p1@ of the pattern, which the desugarer
-- does not have at the cast. Thus such an equality is solved now,
-- before the givens exist.
--
-- A scrutinee type that is a type variable gives no universal
-- arguments, thus the constructor has meta variables for them. With
-- the given @matrix ~ M P xl a@ and the scrutinee type @matrix@, only
-- that outer given proves @matrix ~ M t0 x0 a0@. It is also solved
-- now. In the branch, the givens of the pattern mention @t0@ and
-- @x0@, and the metas stay unsolved.
solveScrutineeEquality :: TcType -> Ct -> TcM [Ct]
solveScrutineeEquality scrutTy scrutCt = do
  family <- isTypeFamilyTyCon
  zonkedScrutTy <- zonkType scrutTy
  let scrutineeIsTyVar = case zonkedScrutTy of
        TcTyVar _ -> True
        _ -> False
  if typeMentionsFamily family zonkedScrutTy
    then do
      result <- solveEquality scrutCt
      pure $ case result of
        EqSolved -> []
        EqStuck stuck -> [stuck]
        EqError _ -> [scrutCt]
    else
      if scrutineeIsTyVar
        then do
          -- A given of an earlier pattern of the same match can
          -- also prove the equality. That given is not in scope
          -- yet, thus an equality that is not solved now stays a
          -- wanted of the pattern, as before.
          before <- getTcState
          result <- solveEquality scrutCt
          case result of
            EqSolved -> pure []
            _ -> [scrutCt] <$ putTcState before
        else pure [scrutCt]

-- | Check a pattern synonym use. The required predicates are wanted at
-- the use. The provided predicates are given to the branch. The annotation
-- records the type arguments, the required evidence and then the provided
-- evidence, and the existential skolems. The desugarer calls the matcher
-- with them. The cast gives the matcher the scrutinee at the result type
-- of the pattern synonym, as for a constructor pattern.
checkPatSynPattern :: Maybe SourceSpan -> Pattern -> Text -> PatSynInfo -> TypeScheme -> [Pattern] -> TcType -> TcM PatternCheck
checkPatSynPattern sp originalPat conName info scheme subPats scrutTy = do
  when (length subPats /= psiArity info) $
    emitError sp (OtherError ("pattern synonym " <> T.unpack conName <> " takes " <> show (psiArity info) <> " arguments, but the pattern gives " <> show (length subPats)))
  -- A variable of the required context is universal, as a variable of the
  -- result type is, also when the result type does not mention it.
  let ForAll _ schemePredicates _ = scheme
      requiredVariables = foldMap predTyVars (take (length (psiReqTheta info)) schemePredicates)
  (conTy, typeArgs, predicates, skolems) <- instantiateConstructorPatternWith requiredVariables scrutTy scheme
  let (requiredPreds, providedPreds) = splitAt (length (psiReqTheta info)) predicates
  (argTys, conResTy) <- splitConTy (length subPats) conTy
  scrutCt <- wantedEq sp scrutTy conResTy
  scrutWanted <- solveScrutineeEquality scrutTy scrutCt
  subCheck <- checkPatterns sp (zip subPats argTys)
  requiredCts <- mapM (predToCt sp conName) requiredPreds
  providedGivens <- mapM (constructorGiven sp conName) providedPreds
  let guarded = not (null providedGivens && null skolems)
      rebuiltPattern = replaceConstructorSubpatterns originalPat (pcPatterns subCheck)
      annotatedPattern =
        annotatePendingPatternAt
          (patternOwnSpan originalPat <|> sp)
          ( (pendingAnnotation conTy typeArgs (map ctEvVar requiredCts <> map ctEvVar providedGivens) [])
              { tcAnnTypeBinders = skolems
              }
          )
          rebuiltPattern
  pure
    subCheck
      { pcWantedCts = simpleWanteds requiredCts <> pcWantedCts subCheck <> (if guarded then simpleWanteds (pcScrutineeCts subCheck) else mempty),
        pcScrutineeCts = scrutWanted <> (if guarded then [] else pcScrutineeCts subCheck),
        pcGivenCts = providedGivens <> pcGivenCts subCheck,
        pcSkolems = skolems <> pcSkolems subCheck,
        pcPatterns = [PTc (PatternCast (pendingCast CastToRight conResTy (ctEvVar scrutCt))) annotatedPattern]
      }

constructorGiven :: Maybe SourceSpan -> Text -> Pred -> TcM Ct
constructorGiven sp constructorName predicate = do
  evidence <- freshEvVar
  bindEvidence evidence (EvGiven predicate)
  let origin = OccurrenceOf constructorName
  pure
    Ct
      { ctPred = predicate,
        ctFlavor = Given,
        ctEvVar = evidence,
        ctOrigin = origin,
        ctProvenance = FromCtOrigin origin,
        ctLoc = sp,
        ctBranchGivens = [],
        ctBranchSkolems = [],
        ctBranchOuterMetas = [],
        ctWrittenPred = predicate,
        ctNestedDepth = 0
      }

instantiateConstructorPattern :: TcType -> TypeScheme -> TcM (TcType, [TcType], [Pred], [TyVarId])
instantiateConstructorPattern = instantiateConstructorPatternWith Set.empty

-- | Instantiate a constructor pattern. The set holds more universal
-- variables than the result type gives.
instantiateConstructorPatternWith :: Set.Set Unique -> TcType -> TypeScheme -> TcM (TcType, [TcType], [Pred], [TyVarId])
instantiateConstructorPatternWith extraUniversals scrutTy (ForAll tyVars predicates body) = do
  matched <- matchConstructorResult (Set.fromList (map tvUnique tyVars)) (constructorResultType body) =<< zonkType scrutTy
  let resultTyVars = constructorResultTyVars body <> extraUniversals
      isUniversal tyVar = tvUnique tyVar `Set.member` resultTyVars
  (substitution, skolems) <- foldM (instantiateTyVar matched isUniversal) (Map.empty, []) tyVars
  let instantiateType = applySubst substitution
      typeArgs = map (instantiateType . TcTyVar) tyVars
  pure
    ( instantiateType body,
      typeArgs,
      map (applySubstPred substitution) predicates,
      skolems
    )
  where
    instantiateTyVar matched isUniversal (substitution, skolems) tyVar = do
      let kind = applySubst substitution (tvKind tyVar)
          extend ty extra = (Map.insert (tvUnique tyVar) ty substitution, skolems <> extra)
      case Map.lookup (tvUnique tyVar) matched of
        Just ty -> pure (extend ty [])
        Nothing
          | isUniversal tyVar -> do
              meta <- freshMetaTvOfKind kind
              pure (extend meta [])
          | otherwise -> do
              skolem <- setTyVarKind kind <$> freshSkolemTv (tvName tyVar)
              recordMatchSkolems [skolem]
              pure (extend (TcTyVar skolem) [skolem])

constructorResultTyVars :: TcType -> Set.Set Unique
constructorResultTyVars = typeTyVars . constructorResultType

-- | The count of value fields in the type of a constructor.
constructorFieldCount :: TcType -> Int
constructorFieldCount (TcFunTy _ result) = 1 + constructorFieldCount result
constructorFieldCount _ = 0

constructorResultType :: TcType -> TcType
constructorResultType (TcFunTy _ result) = constructorResultType result
constructorResultType result = result

-- | Reuse indices that the scrutinee determines through nominal structure.
-- Repeated indices retain the first match. The result constraint checks the rest.
-- A family application cannot determine its arguments.
matchConstructorResult :: Set.Set Unique -> TcType -> TcType -> TcM (Map.Map Unique TcType)
matchConstructorResult variables result scrutinee =
  case result of
    TcTyVar variable
      | tvUnique variable `Set.member` variables ->
          do
            kinds <-
              if Set.null (typeTyVars (tvKind variable) `Set.intersection` variables)
                then pure Map.empty
                else tcTypeKind scrutinee >>= matchConstructorResult variables (tvKind variable)
            pure (Map.insert (tvUnique variable) scrutinee kinds)
    _ -> do
      children <- decomposeNominalEquality result scrutinee
      case children of
        Nothing -> pure Map.empty
        Just pairs -> Map.unions <$> mapM (uncurry (matchConstructorResult variables)) pairs

typeTyVars :: TcType -> Set.Set Unique
typeTyVars ty =
  case ty of
    TcTyVar tyVar -> Set.insert (tvUnique tyVar) (typeTyVars (tvKind tyVar))
    TcMetaTv {} -> Set.empty
    TcArrowTy -> Set.empty
    TcTyLit {} -> Set.empty
    TcKindedTyCon _ kindArguments -> Set.unions (map typeTyVars kindArguments)
    TcTyConApp _ kindArguments arguments -> Set.unions (map typeTyVars (kindArguments <> arguments))
    TcFunTy argument result -> typeTyVars argument <> typeTyVars result
    TcForAllTy tyVar body -> Set.delete (tvUnique tyVar) (typeTyVars body)
    TcQualTy predicates body -> Set.unions (typeTyVars body : map predTyVars predicates)
    TcAppTy function argument -> typeTyVars function <> typeTyVars argument

predTyVars :: Pred -> Set.Set Unique
predTyVars predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> Set.unions (map typeTyVars (classKindArguments <> arguments))
    EqPred left right -> typeTyVars left <> typeTyVars right
    IParamPred _ payload -> typeTyVars payload
    IrredPred constraint -> typeTyVars constraint
    QuantifiedPred variables antecedents consequent ->
      foldr
        (Set.delete . tvUnique)
        (Set.unions (predTyVars consequent : map predTyVars antecedents))
        variables

replaceConstructorSubpatterns :: Pattern -> [Pattern] -> Pattern
replaceConstructorSubpatterns pat subPats =
  case pat of
    PCon name typeArgs _ -> PCon name typeArgs subPats
    PInfix _ op _ ->
      case subPats of
        [lhs, rhs] -> PInfix lhs op rhs
        _ -> pat
    _ -> pat

splitConTy :: Int -> TcType -> TcM ([TcType], TcType)
splitConTy 0 ty = pure ([], ty)
splitConTy n (TcFunTy arg rest) = do
  (args, result) <- splitConTy (n - 1) rest
  pure (arg : args, result)
splitConTy n result = do
  missingArgs <- mapM (const freshMetaTv) [1 .. n]
  pure (missingArgs, result)

-- | The explicit type arguments of a constructor pattern, as the
-- @\@"name"@ of @Forall \@"name" x@.
patternTypeArguments :: Pattern -> [Type]
patternTypeArguments pat =
  case pat of
    PCon _ typeArguments _ -> typeArguments
    _ -> []

-- | Check the explicit type arguments of a constructor pattern against the
-- specified type variables of the constructor, in order. Each argument is
-- an equality with the type that instantiates its variable. As in a pattern
-- signature, a type variable that is not in scope is bound by the pattern,
-- and the equality is then solved at the pattern.
checkConTypeArguments :: Maybe SourceSpan -> Text -> [Type] -> [TcType] -> TcM ([PatternTyVar], [Ct])
checkConTypeArguments _ _ [] _ = pure ([], [])
checkConTypeArguments sp conName typeArguments instantiated
  | length typeArguments > length instantiated = do
      emitError sp (OtherError ("the constructor pattern " <> T.unpack conName <> " has more type arguments than specified type variables"))
      pure ([], [])
  | otherwise = do
      scoped <- getScopedTyVars
      let unbound = List.nub (concatMap (filter (`Map.notMember` scoped) . freeTypeVars) typeArguments)
      boundTyVars <- mapM bindPatternTyVar unbound
      withPatternTyVars boundTyVars $ do
        scoped' <- getScopedTyVars
        equalities <- mapM (checkTypeArgument scoped') (zip typeArguments instantiated)
        let solvedAt eqCt
              | null boundTyVars = pure False
              | otherwise = do
                  result <- solveEquality eqCt
                  pure (case result of EqSolved -> True; _ -> False)
        solved <- mapM solvedAt equalities
        pure (boundTyVars, [eqCt | (eqCt, False) <- zip equalities solved])
  where
    checkTypeArgument scoped (typeArgument, instantiatedTy) = do
      kind <- tcTypeKind =<< zonkType instantiatedTy
      argumentTy <- checkSurfaceType scoped typeArgument kind
      wantedEq sp instantiatedTy argumentTy

-- | The visible binders of a data constructor, when they are not the
-- specified binders of its term scheme. A constructor of this module
-- has them in the checker state, and an imported one in its metadata.
constructorVisibleTyVars :: Entity -> TcType -> TcM (Maybe [TyVarId])
constructorVisibleTyVars target constructorType = do
  local <- lookupConVisibleTyVars target
  case (local, target, resultOf constructorType) of
    (Just tyVars, _, _) -> pure (Just tyVars)
    (Nothing, EntityGlobal global, TcTyCon tyCon _) -> do
      dataType <- lookupDataType tyCon
      let matches constructor =
            dciName constructor == globalNameText global
              && dciOrigin constructor == (globalNamePackage global, globalNameModule global)
      -- A module declares a constructor name one time. Thus a constructor
      -- of the data type is not a constructor of a data family instance
      -- too, and the scan of all the instances is not necessary.
      case List.find matches (maybe [] dtiConstructors dataType) of
        Just constructor -> pure (dciVisibleTyVars constructor)
        Nothing -> do
          familyInstances <- getDataFamilyInstances
          pure (List.find matches (concatMap dfiiConstructors familyInstances) >>= dciVisibleTyVars)
    _ -> pure Nothing
  where
    resultOf ty = case ty of
      TcFunTy _ result -> resultOf result
      _ -> ty

-- | Separate the type abstractions of a constructor pattern from its
-- fields. The type abstractions come first in the source.
splitTypeBinderPatterns :: [Pattern] -> ([TyVarBinder], [Pattern])
splitTypeBinderPatterns patterns =
  ([binder | Just binder <- map typeBinderOf patterns], [pattern | pattern <- patterns, isNothing (typeBinderOf pattern)])
  where
    typeBinderOf pattern =
      case pattern of
        PSourceSpan _ inner -> typeBinderOf inner
        PTypeBinder binder -> Just binder
        _ -> Nothing

-- | Bind each type abstraction of a constructor pattern to the type of the
-- specified variable at its position, as in GHC. In @RL \@a f b x@ with
-- @RL :: (C a, C b) => (a -> a) -> b -> a -> R [a]@, the name @a@ is the
-- existential @a@ of the match.
bindConTypeBinders :: Maybe SourceSpan -> Text -> [TyVarBinder] -> [TcType] -> TcM [PatternTyVar]
bindConTypeBinders sp conName binders specifiedTypes
  | length binders > length specifiedTypes = do
      emitError sp (OtherError ("the constructor pattern " <> T.unpack conName <> " has more type arguments than specified type variables"))
      pure []
  | otherwise =
      forM (zip binders specifiedTypes) $ \(binder, ty) -> do
        kind <- tcTypeKind =<< zonkType ty
        unique <- freshUnique
        pure PatternTyVar {ptvTyVar = mkTyVarId (tyVarBinderName binder) unique kind, ptvType = ty}

-- | Bind the pattern of each required type argument of a constructor
-- pattern. Each pattern comes with the index of its binder between the
-- visible binders of the constructor. A variable pattern is the name of
-- the type of that binder. A wildcard pattern binds nothing.
bindRequiredTypePatterns :: Maybe SourceSpan -> Text -> [(Int, Pattern)] -> [TcType] -> TcM [PatternTyVar]
bindRequiredTypePatterns sp conName patterns specifiedTypes =
  concat <$> mapM bind patterns
  where
    bind (index, pattern') =
      case (binderName pattern', drop index specifiedTypes) of
        (Just Nothing, _) -> pure []
        (Just (Just name), ty : _) -> do
          kind <- tcTypeKind =<< zonkType ty
          unique <- freshUnique
          pure [PatternTyVar {ptvTyVar = mkTyVarId name unique kind, ptvType = ty}]
        _ -> do
          emitError (patternOwnSpan pattern' <|> sp) (OtherError ("unsupported: a required type argument of the constructor pattern " <> T.unpack conName <> " can only have a wildcard pattern or a variable pattern"))
          pure []
    -- The name of a variable pattern, or 'Nothing' for a wildcard.
    binderName pattern' =
      case pattern' of
        PSourceSpan _ inner -> binderName inner
        PParen inner -> binderName inner
        PWildcard -> Just Nothing
        PVar name -> Just (Just (unqualifiedNameText name))
        _ -> Nothing

wantedEq :: Maybe SourceSpan -> TcType -> TcType -> TcM Ct
wantedEq sp left right = do
  ev <- freshEvVar
  pure (mkWantedCt (EqPred left right) ev (AppOrigin sp) sp)

withPatternBindings :: [(UnqualifiedName, TcType)] -> TcM a -> TcM a
withPatternBindings [] action = action
withPatternBindings ((name, ty) : rest) action =
  extendResolvedTermEnv name (TcMonoIdBinder ty) (withPatternBindings rest action)

-- | Run the body of a match in the scope of its checked patterns: their
-- term binders, the type variables their signatures bound, and the givens
-- of their constructors. A nested match solves its branch inside this
-- scope, so it can use these givens too.
withPatternScope :: PatternCheck -> TcM a -> TcM a
withPatternScope patCheck action = do
  givens <- mapM (zonkPred . ctPred) (pcGivenCts patCheck)
  let givesEquality = any isEquality givens
      isEquality predicate = case predicate of
        EqPred left right -> left /= right
        _ -> False
      scope = if givesEquality then withGivenEqualityScope else id
  scope $
    withGivenPredicates (map ctPred (pcGivenCts patCheck)) $
      withPatternTyVars (pcTyVars patCheck) (withPatternBindings (pcBindings patCheck) action)

-- | Whether a pattern can fail to match. A variable, a wildcard, a lazy
-- pattern, and a tuple of such patterns cannot fail. A constructor pattern
-- cannot fail when its type has one constructor and its fields cannot
-- fail. A pattern synonym cannot fail when a @COMPLETE@ pragma names it
-- alone for the scrutinee type and its fields cannot fail, as in GHC.
-- Other pattern synonyms, a list, a literal, and an unboxed sum
-- can fail. A @do@ bind with a pattern that can fail calls @fail@ in its
-- default alternative. The scrutinee type is known only for the outer
-- pattern.
patternCanFail :: Maybe TcType -> Pattern -> TcM Bool
patternCanFail scrutineeType pat =
  case pat of
    PSourceSpan _ inner -> patternCanFail scrutineeType inner
    PTc _ inner -> patternCanFail scrutineeType inner
    PParen inner -> patternCanFail scrutineeType inner
    PAs _ inner -> patternCanFail scrutineeType inner
    PStrict inner -> patternCanFail scrutineeType inner
    PTypeSig inner _ -> patternCanFail scrutineeType inner
    PView _ inner -> patternCanFail Nothing inner
    PVar {} -> pure False
    PWildcard -> pure False
    PIrrefutable {} -> pure False
    PTypeBinder {} -> pure False
    PTypeSyntax {} -> pure False
    PTuple _ items -> anyCanFail items
    PBuiltinCon (BuiltinTuple _ _) _ items -> anyCanFail items
    PCon name _ subPats -> constructorCanFail name subPats
    PInfix lhs op rhs -> constructorCanFail op [lhs, rhs]
    PRecord name fields _ -> constructorCanFail name (map recordFieldValue fields)
    _ -> pure True
  where
    anyCanFail [] = pure False
    anyCanFail (item : items) = do
      itemCanFail <- patternCanFail Nothing item
      if itemCanFail then pure True else anyCanFail items

    constructorCanFail conSyntax subPats = do
      target <- resolvedTermTarget conSyntax
      mBinder <- lookupResolvedTerm (patternNameText conSyntax) target
      mPatSyn <- lookupPatSynTarget target
      case mBinder of
        _
          | Just info <- mPatSyn -> do
              complete <- patSynIsComplete info
              if complete then anyCanFail subPats else pure True
        Just (TcIdBinder (Scheme _ _ _ conTy) _)
          | TcTyCon tyCon _ <- functionResultType conTy -> do
              mDataType <- lookupDataType tyCon
              case mDataType of
                Just info -> siblingsCanFail (dtiConstructors info) subPats
                Nothing -> do
                  -- A data instance constructor belongs to its data family
                  -- instance, whose constructors are its siblings.
                  familyInstances <- getDataFamilyInstances
                  let conName = patternNameText conSyntax
                      siblings =
                        [ dfiiConstructors familyInstance
                        | familyInstance <- familyInstances,
                          TcTyCon familyTyCon _ <- [dfiiFamilyType familyInstance],
                          familyTyCon == tyCon,
                          conName `elem` map dciName (dfiiConstructors familyInstance)
                        ]
                  case siblings of
                    [constructors] -> siblingsCanFail constructors subPats
                    _ -> pure True
        _ -> pure True

    siblingsCanFail constructors subPats =
      case constructors of
        [_] -> anyCanFail subPats
        _ -> pure True

    -- A pragma without a type fits each scrutinee. A pragma with a type
    -- fits a scrutinee of that type.
    patSynIsComplete info = do
      scrutinee <- traverse zonkType scrutineeType
      let fits typeKey =
            case (typeKey, scrutinee) of
              (Nothing, _) -> True
              (Just key, Just (TcTyCon tyCon _)) -> key == EntityGlobal (tyConKey tyCon)
              _ -> False
      pure (any fits (psiCompleteAt info))

    functionResultType ty =
      case ty of
        TcFunTy _ result -> functionResultType result
        _ -> ty

patternNameText :: Name -> Text
patternNameText name =
  case nameQualifier name of
    Nothing -> nameText name
    Just qualifier -> qualifier <> "." <> nameText name

-- | Split the checked type of function equations into one type for each
-- argument pattern and a result type.
--
-- The checked type can show fewer arrows than the equations have patterns.
-- Its result is then equal to an arrow type, but it is not an arrow. An
-- example is an associated family application: with
-- @type D Unit = Unit -> Unit@, the method @f :: a -> D a@ can have the
-- equation @f u x = x@. A wanted equality relates the arrow type of the
-- other arguments to the result that the checked type shows. The first
-- equation gets the pending cast for the FC desugarer.
--
-- The other arguments take their types from the reduced result, when the
-- reduction shows arrows. Thus a pattern of such an argument is checked
-- against its known type, and a GADT match in the body does not have to
-- infer it. In @servant@, the argument of @toLink toA _ l mv@ has the type
-- @If (FoldRequired mods) v (Maybe v)@, and each branch of a match on
-- @SBool (FoldRequired mods)@ uses it at a different type. An argument that
-- the reduced result does not show gets a fresh type.
splitMatchType :: TcType -> [Match] -> TcM ([TcType], TcType, [Match], [Ct])
splitMatchType ty matches =
  case matches of
    first : rest
      | missing > 0 -> do
          reduced <- zonkType shownResult >>= reduceTypeFamilies
          let (revealed, revealedResult) = peel missing reduced
              remaining = missing - length revealed
          fresh <- mapM (const freshMetaTv) [1 .. remaining]
          result <- if remaining == 0 then pure revealedResult else freshMetaTv
          let hidden = revealed <> fresh
          evidence <- freshEvVar
          let arrow = foldr TcFunTy result hidden
              location = knownSourceSpan (matchSourceSpan first)
              wanted = mkWantedCt (EqPred arrow shownResult) evidence (AppOrigin location) location
              cast = pendingMatchArityCast arrow evidence
          pure (shown <> hidden, result, first {matchArityCast = Just cast} : rest, [wanted])
    _ -> pure (shown, shownResult, matches, [])
  where
    arity =
      case matches of
        first : _ -> length (matchPats first)
        [] -> 0
    (shown, shownResult) = peel arity ty
    missing = arity - length shown
    peel count (TcFunTy argument rest)
      | count > 0 =
          let (arguments, result) = peel (count - 1) rest
           in (argument : arguments, result)
    peel _ other = ([], other)
