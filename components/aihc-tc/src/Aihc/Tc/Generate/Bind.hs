{-# LANGUAGE OverloadedStrings #-}

-- | Shared value-binding helpers for expression-local declarations.
module Aihc.Tc.Generate.Bind
  ( InferExpr,
    freeVarsCompStmts,
    freeVarsDecl,
    freeVarsExpr,
    freeVarsMatch,
    checkLocalDecls,
    checkPatternBinding,
    inferLocalDecls,
    inferRhsWithLocals,
    inferGuardQualifiers,
    inferGuardedRhss,
    checkGuardedRhss,
    collectRawSigs,
    replaceFunctionDeclMatches,
    binderType,
    localSigToScheme,
    sigToScheme,
    annotateRecursiveTermOccurrences,
    prepareScrutinee,
  )
where

import Aihc.Tc.Annotations (TcAnnotated (..), pendingAnnotation)
import Aihc.Tc.Constraint
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generalize (GroupQuantification (..))
import Aihc.Tc.Generate.Bind.Annotate
  ( annotateLocalBindingDecls,
    annotateRecursiveOccurrences,
    annotateRecursiveTermOccurrences,
    binderType,
    placeholderFor,
    tiePatternPlaceholder,
    tiePlaceholder,
    withLocalBinders,
    withLocalPlaceholders,
    withReboundLocalBinders,
  )
import Aihc.Tc.Generate.Bind.FreeVars (freeVarsCompStmts, freeVarsDecl, freeVarsExpr, freeVarsMatch)
import Aihc.Tc.Generate.Bind.Group
  ( DeclGroup (..),
    ScopedSigs,
    collectRawSigs,
    distinctLocalBinders,
    groupBinders,
    groupValueDecls,
    isImplicitParamDecl,
    localDeclComponents,
    localSchemeBinders,
    localSigToScheme,
    monomorphicBinder,
    renderGroup,
    replaceFunctionDeclMatches,
    shouldGeneralizeLocal,
  )
import Aihc.Tc.Generate.Bind.Residual
  ( LocalResiduals (..),
    ShapeContext (..),
    generalizedBinders,
    partitionGroupEqualities,
    partitionLocalResiduals,
    proveBranchEqualities,
  )
import Aihc.Tc.Generate.Bind.Solve (rejectEscapingSignatureVariables, solveBoundImplicitParam, solveUnderSignature, strictBinderSignature, withSignatureScope)
import {-# SOURCE #-} Aihc.Tc.Generate.Expr (checkRhs)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Generate.PatternBranch (patternSkolemSubstitution, solvePatternBranch)
import Aihc.Tc.Instantiate (Instantiation (..), instantiate, instantiateWithArgs)
import Aihc.Tc.Kind (explicitForallNames, hasExtraConstraintsWildcard, hasWildcardType, scopedSigTyVars, sigToScheme)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), solveConstraints, solveTree)
import Aihc.Tc.Solve.Congruence (allGivenEqualities)
import Aihc.Tc.Solve.Equality (residualEquality, solveEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, typeMentionsFamily)
import Aihc.Tc.Solve.FunDep (improveFunDepsEarly)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax
  ( SourceSpan,
    Decl (..),
    Expr (..),
    GuardQualifier (..),
    GuardedRhs (..),
    Match (..),
    MultiplicityTag,
    Pattern (..),
    PatternTc (..),
    Rhs (..),
    UnqualifiedName (..),
    ValueDecl (..),
    annotateFunCast,
    annotateRhsCast,
    knownSourceSpan,
    unqualifiedNameText,
  )
import Aihc.Tc.Syntax.Binders (patternBinderName)
import Aihc.Tc.TypeScheme (schemeToType, typeSchemeFromType)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, forM_, unless, void, when, (<=<))
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

type InferExpr = Expr -> TcM (Expr, TcType, WantedConstraints)

-- | Check local declarations and a body that is checked against a type.
-- The groups of the declarations can then use the type (see
-- 'inferLocalDeclGroup').
checkLocalDecls :: InferExpr -> TcType -> [Decl] -> TcM (a, TcType, WantedConstraints) -> TcM ([Decl], a, TcType, WantedConstraints)
checkLocalDecls inferExpr expected decls body =
  withLocalBodyExpected (Just expected) (inferLocalDecls inferExpr decls (withLocalBodyExpected Nothing body))

-- | Infer local declarations, then infer a body under the resulting binders.
inferLocalDecls :: InferExpr -> [Decl] -> TcM (a, TcType, WantedConstraints) -> TcM ([Decl], a, TcType, WantedConstraints)
inferLocalDecls inferExpr decls body
  | not (null decls) && all isImplicitParamDecl decls = inferImplicitParamDecls inferExpr decls body
inferLocalDecls inferExpr decls body = do
  components <- localDeclComponents decls
  case components of
    [_] -> inferLocalDeclGroup inferExpr Set.empty decls body
    _ -> do
      -- A component that the split moved before a binding with a signature
      -- still uses that binding, so every signature of the group is in
      -- scope for all of them. The component that owns such a binder then
      -- leaves it alone, since this binding already gives it its scheme.
      signatureBinders <- localSchemeBinders decls
      signatureKeys <- Set.fromList <$> traverse (resolvedLocalTermKey . fst) signatureBinders
      (annotated, result, ty, cts) <- withLocalBinders signatureBinders (inferComponents signatureKeys components)
      pure (Map.elems (Map.fromList annotated), result, ty, cts)
  where
    -- A component sees the generalized binders of the components it
    -- depends on, like a nested let.
    inferComponents _ [] = do
      (result, ty, cts) <- body
      pure ([], result, ty, cts)
    inferComponents signatureKeys ((indices, componentDecls) : rest) = do
      (componentDecls', (restAnnotated, result), ty, cts) <-
        inferLocalDeclGroup inferExpr signatureKeys componentDecls $ do
          (restAnnotated, result, restTy, restCts) <- inferComponents signatureKeys rest
          pure ((restAnnotated, result), restTy, restCts)
      pure (zip indices componentDecls' <> restAnnotated, result, ty, cts)

-- | Infer one dependency component of local declarations, then infer a body
-- under the resulting binders. The caller gives the binder keys it has
-- already bound to their signature scheme; this group does not bind them
-- again.
inferLocalDeclGroup :: InferExpr -> Set.Set Entity -> [Decl] -> TcM (a, TcType, WantedConstraints) -> TcM ([Decl], a, TcType, WantedConstraints)
inferLocalDeclGroup inferExpr boundSignatureKeys decls body = pushTcLevel $ do
  let groups = groupValueDecls decls
  binders <- distinctLocalBinders (concatMap groupBinders groups)
  allRawSigs <- collectRawSigs decls
  -- A signature with the extra-constraints wildcard, as in @x :: _ => a@,
  -- only gives the shape of the type of its binder. The binder is then
  -- inferred like a binder without a signature, as in GHC. Its
  -- placeholder is the signature with fresh meta-variables, and the
  -- predicates of the signature are wanted.
  --
  -- Each other partial signature is a shape too, when it does not write a
  -- forall. A wildcard can stand for a type with a type variable of the
  -- signature: in @render :: _ -> (Maybe x -> a) -> _@, the result can be
  -- @a@. Thus the type variables cannot be skolems that the wildcards do
  -- not reach. A written forall also binds its names in the equations, so
  -- the names stay skolems.
  let (shapeSigs, rawSigs) = Map.partition isShape allRawSigs
      isShape sig = hasExtraConstraintsWildcard sig || hasWildcardType sig && null (explicitForallNames sig)
  sigs <- traverse localSigToScheme rawSigs
  shapes <- traverse (instantiate <=< sigToScheme) shapeSigs
  shapeCts <- mapM (newWanted (LetOrigin Nothing) Nothing) (concatMap snd (Map.elems shapes))
  let shapeContexts = Map.intersectionWith (\rawSig (_, predicates) -> ShapeContext (hasExtraConstraintsWildcard rawSig) predicates) shapeSigs shapes
      scopedSigs = Map.intersectionWith (\rawSig (ForAll tyVars _ _) -> scopedSigTyVars (explicitForallNames rawSig) tyVars) rawSigs sigs
  placeholders <- traverse (placeholderFor sigs (Map.map fst shapes)) binders
  let placeholderMap = Map.fromList [(key, ty) | (_, key, ty) <- placeholders]
  binderSet <- Set.fromList <$> traverse resolvedLocalTermKey binders
  shouldGen <- shouldGeneralizeLocal binderSet decls
  expectedBody <- localBodyExpected
  -- A generalized group without a signature does not see the given
  -- equalities that enclose it.
  enclosingEqualities <- allGivenEqualities =<< mapM zonkPred =<< getGivenPredicates
  let hidesGivens = shouldGen && not (null enclosingEqualities) && any (`Map.notMember` sigs) (Set.toList binderSet)
      inferredGroup :: TcM b -> TcM b
      inferredGroup = if hidesGivens then withInferredGroup else id
  -- A group that is not generalized has monomorphic binders, and its
  -- constraints go to the enclosing scope unsolved. Thus the body can
  -- come first, and its uses then fix the types of the binders. GHC
  -- solves the constraints in any order, and a GADT match in a binding
  -- needs this. In @zipA f x y = go x y where go AE AE = AE; go (AX a
  -- u) (AX b v) = ...@, the first equation alone fixes the result type
  -- of @go@ to @A 'E@ under the given @c0 ~ 'E@. The use @go x y :: A
  -- c@ fixes it to @A c@, and the given then proves @A 'E ~ A c@.
  --
  -- Thus a group with a match that gives an equality is checked again
  -- after the body. The first order stays when the second order reports
  -- an error.
  let checkBodyFirst beforeGroup errorsBeforeGroup = do
        failed <- saveTcSnapshot
        restoreTcSnapshot beforeGroup
        (bodyResult, bodyTy, rawBodyCts) <- withLocalUsesFirst False body
        -- The caller relates the type of the body to the expected type
        -- later. The equations need that relation now.
        forM_ expectedBody (void . unifyTypes bodyTy)
        -- The uses give the binders their types by equalities. These are
        -- solved now, so that the equations see the types.
        let (bodyEqualities, otherBodyCts) = partition plainEquality (wcSimple rawBodyCts)
            plainEquality ct = case ctPred ct of
              EqPred {} -> null (ctBranchGivens ct)
              _ -> False
        solvedBody <- solveConstraints bodyEqualities
        let bodyCts = rawBodyCts {wcSimple = srResidual solvedBody <> inertDicts (srInerts solvedBody) <> otherBodyCts}
        groupInferences <- withLocalBodyExpected Nothing (withLocalUsesFirst True (mapM (inferLocalGroup inferExpr sigs scopedSigs placeholderMap) groups))
        errors <- currentErrorCount
        if errors > errorsBeforeGroup
          then Nothing <$ restoreTcSnapshot failed
          else do
            let groupResults = [(group, cts) | (group, cts, _) <- groupInferences]
            monoBinders <- traverse (monomorphicBinder sigs placeholderMap) binders
            decls' <- annotateLocalBindingDecls Set.empty monoBinders (concatMap (renderGroup . fst) groupResults)
            pure (Just (decls', bodyResult, bodyTy, foldMap snd groupResults <> bodyCts))
  withLocalPlaceholders sigs [placeholder | placeholder@(_, key, _) <- placeholders, not (Set.member key boundSignatureKeys)] $ do
    beforeGroup <- saveTcSnapshot
    errorsBeforeGroup <- currentErrorCount
    givenBranchesBeforeGroup <- givenBranchCount
    groupInferences <- inferredGroup . withLocalBodyExpected Nothing $ withLocalUsesFirst False (mapM (inferLocalGroup inferExpr sigs scopedSigs placeholderMap) groups)
    let groupResults = [(group, cts) | (group, cts, _) <- groupInferences]
        bindingCts = simpleWanteds shapeCts <> foldMap snd groupResults
        -- A binder that a pattern binds to a polymorphic field keeps the
        -- field type, as a binder with a signature keeps its signature.
        patternSchemes = Map.unions [schemes | (_, _, schemes) <- groupInferences]
        binderSchemes = Map.union sigs patternSchemes
        -- An equality that left a match with a given equality waits for
        -- the enclosing scope (see 'solvePatternBranch'). A generalization
        -- would solve it now and fix the meta variables of the binders
        -- through the givens. GHC does not quantify over such a meta
        -- variable. In @let showText x = case testEquality (typeRep \@a)
        -- (typeRep \@Text) of Just Refl -> x; Nothing -> pack (show x)@,
        -- the first branch leaves @t ~ Text@ for the type @t@ of @x@. The
        -- use @showText v@ with @v :: a@ fixes @t := a@, and the given
        -- @a ~ Text@ then proves the equality. Thus the group stays
        -- monomorphic.
        (branchEqualities, otherBindingCts) = partition branchEquality (wcSimple bindingCts)
        branchEquality ct = case ctPred ct of
          EqPred {} -> not (null (ctBranchGivens ct))
          _ -> False
    -- The variables of a closed scope leave it, but its givens do not. Thus
    -- the equalities of the group first fix the binders without these
    -- givens. In @[y | (TInt, x) <- ps, let y = x, then f]@ with @x :: a@
    -- and the given @a ~ Int@, the type of @y@ must be @a@.
    -- Solve only equalities here. The list of givens is shorter in this step,
    -- so do not solve class constraints with it.
    withClosedScopeGivens $ do
      (groupEqualities, _) <- partitionGroupEqualities (wcSimple bindingCts)
      mapM_ solveEquality groupEqualities
    -- A branch equality can get its proof from its own givens after the
    -- equalities without givens of the group. Then it fixes no meta
    -- variable, and the group is generalized, as in GHC. In @cheat p =
    -- case p of PInt -> 1; _ -> dflt p@ with @dflt :: Prompt r -> r@, the
    -- last branch fixes the result type @b@ to the index @a@ of @p@. The
    -- branch equality @b ~ Int@ is then @a ~ Int@, and the given @a ~ Int@
    -- of the first branch proves it. Thus @cheat :: forall a. Prompt a ->
    -- a@.
    branchEqualitiesProved <-
      if not shouldGen || null branchEqualities
        then pure (null branchEqualities)
        else proveBranchEqualities (Map.elems placeholderMap) otherBindingCts branchEqualities
    if shouldGen && branchEqualitiesProved
      then do
        -- An implication that the group does not solve goes to the
        -- enclosing scope, which can fix its meta variables.
        solveResult <- inferredGroup (solveTree bindingCts)
        residuals <- partitionLocalResiduals shapeContexts binderSet placeholderMap groups binders solveResult
        -- The group is one strongly connected component. Each binding of
        -- it can use the others, so each binder quantifies the type
        -- variables of the whole group. The binders of one pattern binding
        -- only select parts of one right-hand side.
        let quantification
              | length (filter (not . null . groupBinders) groups) > 1 = QuantifyGroupVariables
              | otherwise = QuantifyOwnVariables
        polyBinders <- generalizedBinders quantification binderSchemes placeholderMap residuals binders
        decls' <- annotateLocalBindingDecls (Set.difference binderSet (Map.keysSet binderSchemes)) polyBinders (concatMap (renderGroup . fst) groupResults) >>= annotateRecursiveOccurrences polyBinders
        withReboundLocalBinders polyBinders $ do
          (bodyResult, bodyTy, bodyCts) <- body
          pure (decls', bodyResult, bodyTy, WantedConstraints (localResidualOuterCts residuals) (localResidualImplications residuals) <> bodyCts)
      else do
        givenBranchesAfterGroup <- givenBranchCount
        bodyFirst <-
          if givenBranchesAfterGroup > givenBranchesBeforeGroup && Map.null patternSchemes
            then checkBodyFirst beforeGroup errorsBeforeGroup
            else pure Nothing
        case bodyFirst of
          Just result -> pure result
          Nothing -> do
            -- The equalities of the group without givens are solved now.
            -- A GADT branch of the body can then not fix a meta variable
            -- of a binder through its givens. In @f t value | Just Refl
            -- <- isA t = withHead x where withHead h = keep value@, the
            -- given @s ~ A@ would otherwise fix the result of @withHead@
            -- to @A@, not to @s@.
            (groupEqualities, otherGroupCts) <- partitionGroupEqualities (wcSimple bindingCts)
            solvedGroup <- solveConstraints groupEqualities
            let groupCts = bindingCts {wcSimple = srResidual solvedGroup <> inertDicts (srInerts solvedGroup) <> otherGroupCts}
            monoBinders <- traverse (monomorphicBinder binderSchemes placeholderMap) binders
            decls' <- annotateLocalBindingDecls Set.empty monoBinders (concatMap (renderGroup . fst) groupResults)
            -- The body sees the placeholders of the other binders.
            polymorphicPatternBinders <- filterM (fmap (`Map.member` patternSchemes) . resolvedLocalTermKey . fst) monoBinders
            let monoTypes = [ty | (_, TcMonoIdBinder ty) <- monoBinders]
            withReboundLocalBinders polymorphicPatternBinders . withMonoLocalBinderTypes monoTypes $ do
              (bodyResult, bodyTy, bodyCts) <- body
              pure (decls', bodyResult, bodyTy, groupCts <> bodyCts)

-- | Infer a group of implicit-parameter bindings, then infer the body.
--
-- Each right-hand side sees only the enclosing bindings. The body sees the
-- new bindings. The group solves each wanted implicit parameter of the body
-- that has a bound name. Other wanted constraints of the body float out.
inferImplicitParamDecls :: InferExpr -> [Decl] -> TcM (a, TcType, WantedConstraints) -> TcM ([Decl], a, TcType, WantedConstraints)
inferImplicitParamDecls inferExpr decls body = do
  bindings <- mapM (inferImplicitParamDecl inferExpr) decls
  (bodyResult, bodyTy, bodyCts) <- body
  let bound = [(name, ty) | (_, name, ty, _) <- bindings]
  remainingCts <- concat <$> mapM (solveBoundImplicitParam bound) (wcSimple bodyCts)
  pure
    ( [decl | (decl, _, _, _) <- bindings],
      bodyResult,
      bodyTy,
      mconcat [cts | (_, _, _, cts) <- bindings] <> bodyCts {wcSimple = remainingCts}
    )

inferImplicitParamDecl :: InferExpr -> Decl -> TcM (Decl, Text, TcType, WantedConstraints)
inferImplicitParamDecl inferExpr decl =
  case decl of
    DeclSourceSpan ann inner -> do
      (inner', name, ty, cts) <- inferImplicitParamDecl inferExpr inner
      pure (DeclSourceSpan ann inner', name, ty, cts)
    DeclTc ann inner -> do
      (inner', name, ty, cts) <- inferImplicitParamDecl inferExpr inner
      pure (DeclTc ann inner', name, ty, cts)
    DeclError err inner -> do
      (inner', name, ty, cts) <- inferImplicitParamDecl inferExpr inner
      pure (DeclError err inner', name, ty, cts)
    DeclImplicitParam name expr maybeDecls -> do
      (expr', maybeDecls', ty, cts) <-
        case maybeDecls of
          Nothing -> do
            (expr', ty, cts) <- inferExpr expr
            pure (expr', Nothing, ty, cts)
          Just whereDecls -> do
            (whereDecls', expr', ty, cts) <- inferLocalDecls inferExpr whereDecls (inferExpr expr)
            pure (expr', Just whereDecls', ty, cts)
      let annotated = DeclTc ty (DeclImplicitParam name expr' maybeDecls')
      pure (annotated, name, ty, cts)
    _ -> abortTc "implicit-parameter group contains another declaration"

-- | Infer an RHS, processing attached @where@ declarations first.
inferRhsWithLocals :: InferExpr -> Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
inferRhsWithLocals inferExpr rhs =
  case rhs of
    UnguardedRhs sp rhsInfos expr maybeDecls ->
      case maybeDecls of
        Nothing -> do
          (expr', ty, cts) <- inferExpr expr
          pure (UnguardedRhs sp rhsInfos expr' Nothing, ty, cts)
        Just decls -> do
          (decls', expr', ty, cts) <- inferLocalDecls inferExpr decls (inferExpr expr)
          pure (UnguardedRhs sp rhsInfos expr' (Just decls'), ty, cts)
    GuardedRhss anns rhsInfos guardedRhss maybeDecls ->
      case maybeDecls of
        Nothing -> do
          (guardedRhss', ty, cts) <- inferGuardedRhss inferExpr guardedRhss
          pure (GuardedRhss anns rhsInfos guardedRhss' Nothing, ty, cts)
        Just decls -> do
          (decls', guardedRhss', ty, cts) <- inferLocalDecls inferExpr decls (inferGuardedRhss inferExpr guardedRhss)
          pure (GuardedRhss anns rhsInfos guardedRhss' (Just decls'), ty, cts)

-- | Infer guarded alternatives. Each body has the shared result type.
inferGuardedRhss :: InferExpr -> [GuardedRhs Expr] -> TcM ([GuardedRhs Expr], TcType, WantedConstraints)
inferGuardedRhss inferExpr guardedRhss = do
  resultTy <- freshMetaTv
  checkGuardedRhss inferExpr inferExpr resultTy guardedRhss

-- | Type-check guarded alternatives against a known result type.
-- The caller gives a function that checks one body against that type.
-- A guarded body then gets the result type, as an unguarded body does.
checkGuardedRhss :: InferExpr -> InferExpr -> TcType -> [GuardedRhs Expr] -> TcM ([GuardedRhs Expr], TcType, WantedConstraints)
checkGuardedRhss inferExpr checkBody resultTy guardedRhss = do
  results <- mapM (inferGuardedRhs inferExpr checkBody resultTy) guardedRhss
  pure (map fst results, resultTy, foldMap snd results)

inferGuardedRhs :: InferExpr -> InferExpr -> TcType -> GuardedRhs Expr -> TcM (GuardedRhs Expr, WantedConstraints)
inferGuardedRhs inferExpr checkBody resultTy guardedRhs = do
  let sp = knownSourceSpan (guardedRhsSourceSpan guardedRhs)
  (qualifiers', body', cts) <-
    inferGuardQualifiers inferExpr sp resultTy (guardedRhsGuards guardedRhs) $ do
      (body', bodyTy, bodyCts) <- checkBody (guardedRhsBody guardedRhs)
      bodyCt <- wantedEq sp bodyTy resultTy
      pure (annotateFunCast resultTy (ctEvVar bodyCt) body', bodyCts <> simpleWanted bodyCt)
  pure (guardedRhs {guardedRhsGuards = qualifiers', guardedRhsBody = body'}, cts)

-- | Infer guard qualifiers from left to right. A pattern guard and a let
-- guard bind names for the qualifiers and the body that follow them.
inferGuardQualifiers :: InferExpr -> Maybe SourceSpan -> TcType -> [GuardQualifier] -> TcM (a, WantedConstraints) -> TcM ([GuardQualifier], a, WantedConstraints)
inferGuardQualifiers inferExpr sp resultTy qualifiers rest =
  case qualifiers of
    [] -> do
      (result, cts) <- rest
      pure ([], result, cts)
    GuardSourceSpan ann inner : more -> do
      (qualifiers', result, cts) <- inferGuardQualifiers inferExpr sp resultTy (inner : more) rest
      case qualifiers' of
        inner' : more' -> pure (GuardSourceSpan ann inner' : more', result, cts)
        [] -> pure ([], result, cts)
    GuardExpr condition : more -> do
      (condition', conditionTy, conditionCts) <- inferExpr condition
      boolTy <- boolType
      conditionCt <- wantedEq sp conditionTy boolTy
      (more', result, cts) <- inferGuardQualifiers inferExpr sp resultTy more rest
      pure (GuardExpr (annotateFunCast boolTy (ctEvVar conditionCt) condition') : more', result, conditionCts <> simpleWanted conditionCt <> cts)
    GuardPat pat scrutinee : more -> do
      (scrutinee', scrutineeTy, scrutineeCts) <- inferExpr scrutinee
      -- A pattern guard is a case with one alternative.
      prepareScrutinee (wcSimple scrutineeCts)
      pushTcLevel $ do
        patCheck <- checkPattern sp pat scrutineeTy
        (more', result, cts) <- withPatternScope patCheck (inferGuardQualifiers inferExpr sp resultTy more rest)
        remainingCts <- solvePatternBranch sp patCheck cts
        let pat' = annotatePatternBindings (pcBindings patCheck) (checkedPattern patCheck)
        pure (GuardPat pat' scrutinee' : more', result, scrutineeCts <> remainingCts)
    GuardLet decls : more -> do
      (decls', (more', result), _ty, cts) <-
        inferLocalDecls inferExpr decls $ do
          (more', result, cts) <- inferGuardQualifiers inferExpr sp resultTy more rest
          pure ((more', result), resultTy, cts)
      pure (GuardLet decls' : more', result, cts)

-- | Connect application results before constructor patterns refine their indices.
--
-- A functional dependency can also give the type of the scrutinee, and a
-- given of an enclosing branch can be necessary for it. In @case asFn f of
-- Just IntToReal -> case asApp (first arrays) of Just (MapOver g args) ->
-- ...@, the given @(ctx '::> d) ~ ('EmptyCtx '::> 'IntTy)@ selects the
-- instance @Field1 (Assignment1 f t) (f t)@ for the wanted @Field1
-- (Assignment w (ctx '::> d)) t0@. The improvement gives @t0@ before the
-- inner pattern refines its indices. Otherwise the givens of the inner
-- pattern hold meta variables that only a later solve fixes.
prepareScrutinee :: [Ct] -> TcM ()
prepareScrutinee constraints = do
  -- An equality that left a branch with its givens stays with the solver.
  -- The scrutinee @case s of SReg -> reg; SAuth -> pure NoACD@ of a do
  -- bind gives one equality for each branch. A solve here would fix the
  -- result type from the first branch, and the second branch then fails.
  -- The solver puts such an equality after the plain equalities.
  mapM_ prepare [constraint | constraint <- constraints, null (ctBranchGivens constraint)]
  givens <- getGivenPredicates
  let dictionaries = [constraint | constraint@Ct {ctPred = ClassPred {}} <- constraints]
  improved <- if null dictionaries then pure False else improveFunDepsEarly givens dictionaries
  -- An equality that waits for the givens of an argument, as the type of
  -- the argument @r@ of @r \\ d@ waits for the given @c@, also stays with
  -- the solver. The improvement can give @c@ its form, but a unification
  -- here would fix the type of the scrutinee without the givens.
  when improved (mapM_ prepare [constraint | constraint <- constraints, null (ctBranchGivens constraint)])
  where
    prepare constraint = case ctPred constraint of
      EqPred {} -> do
        _ <- solveEquality constraint
        pure ()
      _ -> pure ()

-- | Infer one group of local declarations. The result also gives the
-- binders that a pattern binds to a polymorphic constructor field, with the
-- field type.
inferLocalGroup :: InferExpr -> Map Entity TypeScheme -> ScopedSigs -> Map Entity TcType -> DeclGroup -> TcM (DeclGroup, WantedConstraints, Map Entity TypeScheme)
inferLocalGroup inferExpr sigs scopedSigs placeholders group =
  case group of
    MergedFunctionBind name decls matches -> do
      (matches', _ty, cts) <- inferLocalFunction inferExpr sigs scopedSigs placeholders name matches
      pure (MergedFunctionBind name (replaceFunctionDeclMatches matches' decls) matches', cts, Map.empty)
    SingleDecl decl -> do
      (decl', cts, schemes) <- inferLocalSingleDecl inferExpr sigs scopedSigs placeholders decl
      pure (SingleDecl decl', cts, schemes)

inferLocalSingleDecl :: InferExpr -> Map Entity TypeScheme -> ScopedSigs -> Map Entity TcType -> Decl -> TcM (Decl, WantedConstraints, Map Entity TypeScheme)
inferLocalSingleDecl inferExpr sigs scopedSigs placeholders decl =
  case decl of
    DeclSourceSpan ann inner -> do
      (inner', cts, schemes) <- inferLocalSingleDecl inferExpr sigs scopedSigs placeholders inner
      pure (DeclSourceSpan ann inner', cts, schemes)
    DeclTc ann inner -> do
      (inner', cts, schemes) <- inferLocalSingleDecl inferExpr sigs scopedSigs placeholders inner
      pure (DeclTc ann inner', cts, schemes)
    DeclError err inner -> do
      (inner', cts, schemes) <- inferLocalSingleDecl inferExpr sigs scopedSigs placeholders inner
      pure (DeclError err inner', cts, schemes)
    DeclValue valueDecl ->
      case valueDecl of
        PatternBind mult pat rhs ->
          case patternBinderName pat of
            Just name -> do
              (rhs', _ty, cts) <- inferLocalPatternBind inferExpr sigs scopedSigs placeholders name rhs
              pure (DeclValue (PatternBind mult pat rhs'), cts, Map.empty)
            Nothing -> do
              signature <- strictBinderSignature sigs pat
              case signature of
                Just (name, scheme) -> do
                  (decl', cts) <- inferStrictSignatureBind inferExpr sigs scopedSigs placeholders mult pat name scheme rhs
                  pure (decl', cts, Map.empty)
                Nothing -> inferLocalPatternDecl inferExpr placeholders mult pat rhs
        FunctionBind name matches -> do
          (matches', _ty, cts) <- inferLocalFunction inferExpr sigs scopedSigs placeholders name matches
          pure (DeclValue (FunctionBind name matches'), cts, Map.empty)
    _ -> pure (decl, mempty, Map.empty)

-- | Infer a local pattern binding that binds more than one name, or that
-- has a bang on a binder without a signature.
--
-- A constructor field can have a polymorphic type, such as the field of
-- @newtype Box = Box (forall a. a -> a)@. A binder of that field keeps the
-- polymorphic type, as in GHC. A placeholder is a monotype, so such a
-- binder is not tied to its placeholder. The result gives the binder with
-- its type, and the group binds it with this type.
inferLocalPatternDecl :: InferExpr -> Map Entity TcType -> MultiplicityTag -> Pattern -> Rhs Expr -> TcM (Decl, WantedConstraints, Map Entity TypeScheme)
inferLocalPatternDecl inferExpr placeholders mult pat rhs = do
  (rhs', rhsTy, rhsCts) <- inferRhsWithLocals inferExpr rhs
  -- The pattern is a case with one alternative. The right-hand side is
  -- outside the match, thus the givens of the pattern must not prove its
  -- equalities. In an instance method, @typeOf x@ with
  -- @x :: SymExpr B ('FloatTy q)@ has an equality with a family
  -- application. Solved in the branch, its proof can use the given
  -- @'FloatTy q ~ 'FloatTy p1@ of the pattern. Thus such an equality is
  -- solved now, before the givens exist.
  family <- isTypeFamilyTyCon
  rhsWanted <- concat <$> mapM (solveFamilyEquality family) (wcSimple rhsCts)
  -- The enclosing scope solves the constraints of the right-hand side. In
  -- @let TColumn c = interpret \@Bool df@, where @TColumn :: Columnable a =>
  -- Column -> TypedColumn a@, the right-hand side needs @Show Bool@ and the
  -- pattern gives @Show Bool@. The dictionary of the given exists only after
  -- the match.
  (pat', bindings, patternCts) <- checkPatternBinding Nothing pat rhsTy
  let (polymorphic, monomorphic) = partition (isSigmaType . snd) bindings
  cts <- traverseSimpleWanteds (\simple -> foldM (tiePatternPlaceholder placeholders) simple monomorphic) (rhsCts {wcSimple = rhsWanted} <> patternCts)
  schemes <- Map.fromList <$> mapM (\(name, ty) -> (,typeSchemeFromType ty) <$> resolvedLocalTermKey name) polymorphic
  -- The declaration records the type of the right-hand side.
  -- 'annotateLocalBindingDecl' generalizes it with the group.
  pure (DeclTc rhsTy (DeclValue (PatternBind mult pat' rhs')), cts, schemes)
  where
    solveFamilyEquality family constraint = case ctPred constraint of
      EqPred left right -> do
        left' <- zonkType left
        right' <- zonkType right
        if typeMentionsFamily family left' || typeMentionsFamily family right'
          then residualEquality constraint
          else pure [constraint]
      _ -> pure [constraint]

-- | Check the pattern of a local or a top-level pattern binding against the
-- type of its right-hand side. The result is the checked pattern, the type
-- of each binder, and the constraints of the pattern.
--
-- The pattern is a match, thus its level is one below the binding. The
-- givens of the pattern hold only for the constraints of the pattern. A
-- binder is in scope outside the match. Thus its type cannot mention an
-- existential type variable of the pattern. The result does not contain a
-- binder with such a type, because its error is already reported. With the
-- type, the enclosing scope would report the same escape again.
checkPatternBinding :: Maybe SourceSpan -> Pattern -> TcType -> TcM (Pattern, [(UnqualifiedName, TcType)], WantedConstraints)
checkPatternBinding sourceSpan pat rhsTy = pushTcLevel $ do
  patCheck <- checkPatterns sourceSpan [(pat, rhsTy)]
  branchCts <- solvePatternBranch sourceSpan patCheck mempty
  patternBindings <- mapM (\(name, ty) -> (name,) <$> zonkType ty) (pcBindings patCheck)
  -- A binder can have a type with an existential of the pattern, which the
  -- givens make equal to a type of the enclosing scope: @let FloatRepr p =
  -- typeOf x@ with @x :: E ('FloatBase q)@ gives @p :: PrecRepr p1@ and the
  -- given @'FloatBase q ~ 'FloatBase p1@. As in GHC, the binder gets the
  -- type of the enclosing scope, @PrecRepr q@, and a cast inside the match
  -- changes the value to that type.
  substitution <- patternSkolemSubstitution patCheck
  let skolems = pcSkolems patCheck
      escapes ty = any (`typeMentionsTyVar` ty) skolems
  casts <-
    fmap catMaybes . forM patternBindings $ \(name, ty) ->
      let target = applySubst substitution ty
       in if escapes ty && not (escapes target)
            then Just . (name,target,) <$> newWanted (LetOrigin sourceSpan) sourceSpan (EqPred ty target)
            else pure Nothing
  patternCts <-
    if null casts
      then pure branchCts
      else (branchCts <>) <$> solvePatternBranch sourceSpan patCheck {pcWantedCts = mempty, pcScrutineeCts = []} (simpleWanteds [ct | (_, _, ct) <- casts])
  let castTypes = [(name, target) | (name, target, _) <- casts]
      bindings = [(name, fromMaybe ty (lookup name castTypes)) | (name, ty) <- patternBindings]
      (escaping, valid) = partition (escapes . snd) bindings
      castPattern = castPatternBinders [(name, (target, ctEvVar ct)) | (name, target, ct) <- casts] (checkedPattern patCheck)
  unless (null escaping) $
    emitError sourceSpan (OtherError ("an existential type variable escapes the pattern binding of " <> T.unpack (T.intercalate ", " (map (unqualifiedNameText . fst) escaping))))
  pure (annotatePatternBindings bindings castPattern, valid, patternCts)

-- | Infer a binding @!x = e@ where @x@ has a signature. The signature can
-- make @x@ polymorphic, although the group is not generalized. The
-- right-hand side is checked against the signature, as for @x = e@. The
-- binding is forced at one instance of the signature, as in GHC. The
-- pattern records this instance: the type arguments and the evidence that
-- the desugarer applies the binder to before it forces the value.
inferStrictSignatureBind :: InferExpr -> Map Entity TypeScheme -> ScopedSigs -> Map Entity TcType -> MultiplicityTag -> Pattern -> UnqualifiedName -> TypeScheme -> Rhs Expr -> TcM (Decl, WantedConstraints)
inferStrictSignatureBind inferExpr sigs scopedSigs placeholders mult pat name scheme rhs = do
  (rhs', _ty, cts) <- inferLocalPatternBind inferExpr sigs scopedSigs placeholders name rhs
  instantiation <- instantiateWithArgs scheme
  forceCts <- mapM wantedForce (instPreds instantiation)
  let forcePending = pendingAnnotation (instType instantiation) (instTypeArgs instantiation) (map ctEvVar forceCts) []
      pat' = PTc PatternInstantiation (PTc (PatternType (fromTcAnnotation forcePending)) pat)
      declPending = schemeToType scheme
  pure (DeclTc declPending (DeclValue (PatternBind mult pat' rhs')), cts <> simpleWanteds forceCts)
  where
    wantedForce = newWanted (LetOrigin Nothing) Nothing

inferLocalFunction :: InferExpr -> Map Entity TypeScheme -> ScopedSigs -> Map Entity TcType -> UnqualifiedName -> [Match] -> TcM ([Match], TcType, WantedConstraints)
inferLocalFunction inferExpr sigs scopedSigs placeholders name matches = do
  key <- resolvedLocalTermKey name
  (matches', ty, cts) <-
    case Map.lookup key sigs of
      Just scheme -> withSignatureScope scheme $ do
        let ForAll _ sigPredicates _ = scheme
            sigTy = fromMaybe (typeSchemeBody scheme) (Map.lookup key placeholders)
        (argTys, resTy, arityMatches, arityCts) <- splitMatchType sigTy matches
        -- The signature's context is a given for the body, so a
        -- pattern-match implication inside it can discharge a wanted
        -- against it.
        results <-
          withScopedTyVars (Map.findWithDefault Map.empty key scopedSigs) $
            withGivenPredicates sigPredicates $
              mapM (tcMatchEquation argTys resTy) arityMatches
        let matches' = map fst results
            matchCts = simpleWanteds arityCts <> foldMap snd results
        residualCts <- solveUnderSignature scheme matchCts
        rejectEscapingSignatureVariables name scheme
        pure (matches', sigTy, residualCts)
      Nothing -> do
        usesFirst <- localUsesFirst
        knownTy <- traverse zonkType (Map.lookup key placeholders)
        case knownTy of
          Just placeholderTy
            | usesFirst,
              not (isMeta placeholderTy),
              arrowCount placeholderTy >= maybe 0 (length . matchPats) (listToMaybe matches) ->
                checkMatchesAgainst placeholderTy matches
          _ -> tcMatches inferExpr matches
  cts' <- traverseSimpleWanteds (tiePlaceholder placeholders key ty) cts
  pure (matches', ty, cts')

inferLocalPatternBind :: InferExpr -> Map Entity TypeScheme -> ScopedSigs -> Map Entity TcType -> UnqualifiedName -> Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
inferLocalPatternBind inferExpr sigs scopedSigs placeholders name rhs = do
  key <- resolvedLocalTermKey name
  maybe id withSignatureScope (Map.lookup key sigs) (inferLocalPatternBindIn inferExpr sigs scopedSigs placeholders key name rhs)

inferLocalPatternBindIn :: InferExpr -> Map Entity TypeScheme -> ScopedSigs -> Map Entity TcType -> Entity -> UnqualifiedName -> Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
inferLocalPatternBindIn inferExpr sigs scopedSigs placeholders key name rhs = do
  let signature = Map.lookup key sigs
      signatureTy = (\scheme -> fromMaybe (typeSchemeBody scheme) (Map.lookup key placeholders)) <$> signature
  -- When the uses came first (see 'inferLocalDeclGroup'), the body gets the
  -- type that they gave the binder.
  usesFirst <- localUsesFirst
  usedTy <- traverse zonkType (Map.lookup key placeholders)
  (rhs', rhsTy, rhsCts) <-
    withScopedTyVars (Map.findWithDefault Map.empty key scopedSigs) $
      case signatureTy of
        -- The body gets the type of the signature, as at the top level. A
        -- case branch that a GADT match refines then does not fix the type
        -- of the other branches: @toBinary = case scope of SUser ->
        -- ruleBinary; SSystem -> id@ in Cabal. A guarded body is compared
        -- with that type inside its guards. A pattern guard can bind a given
        -- equality that the comparison needs: @m | IxEq <- appendIndices =
        -- k@ with @m :: b -> Curry ks i@ and @k :: b -> Curry is (Curry js
        -- i)@.
        -- The context of the signature is a given there too.
        Just expected
          | Just (ForAll _ sigPredicates _) <- signature ->
              withGivenPredicates sigPredicates (checkRhs expected rhs)
        _
          | usesFirst,
            Just placeholderTy <- usedTy,
            not (isMeta placeholderTy) ->
              checkRhs placeholderTy rhs
        _ -> inferRhsWithLocals inferExpr rhs
  let ty = fromMaybe (maybe rhsTy typeSchemeBody signature) (Map.lookup key placeholders)
  -- Keep the proof from the inferred type to the binder type.
  -- A given equality can refine the placeholder. The source expression
  -- keeps its original type.
  bindCt <- newWanted (LetOrigin Nothing) Nothing (EqPred rhsTy ty)
  cts <- case signature of
    Just scheme -> do
      residualCts <- solveUnderSignature scheme (simpleWanted bindCt <> rhsCts)
      rejectEscapingSignatureVariables name scheme
      pure residualCts
    Nothing -> pure (rhsCts <> simpleWanted bindCt)
  pure (annotateRhsCast ty (ctEvVar bindCt) rhs', ty, cts)

-- | Check the equations of a binder against the type that its uses gave
-- it (see 'inferLocalDeclGroup'). The type is a monotype.
checkMatchesAgainst :: TcType -> [Match] -> TcM ([Match], TcType, WantedConstraints)
checkMatchesAgainst ty [] = pure ([], ty, mempty)
checkMatchesAgainst ty matches@(m0 : _)
  | null (matchPats m0) = do
      results <- forM matches $ \match -> do
        (rhs', rhsTy, rhsCts) <- checkRhs ty (matchRhs match)
        let rhsLocation = (<|>) (rhsSourceSpan (matchRhs match)) (knownSourceSpan (matchSourceSpan match))
        eqCt <- wantedEq rhsLocation rhsTy ty
        pure (match {matchRhs = annotateRhsCast ty (ctEvVar eqCt) rhs'}, rhsCts <> simpleWanted eqCt)
      pure (map fst results, ty, foldMap snd results)
  | otherwise = do
      (argTys, resTy, arityMatches, arityCts) <- splitMatchType ty matches
      results <- mapM (tcMatchEquation argTys resTy) arityMatches
      pure (map fst results, ty, simpleWanteds arityCts <> foldMap snd results)

isMeta :: TcType -> Bool
isMeta ty = case ty of
  TcMetaTv {} -> True
  _ -> False

arrowCount :: TcType -> Int
arrowCount ty = case ty of
  TcFunTy _ result -> 1 + arrowCount result
  _ -> 0

tcMatches :: InferExpr -> [Match] -> TcM ([Match], TcType, WantedConstraints)
tcMatches _ [] = do
  ty <- freshMetaTv
  pure ([], ty, mempty)
tcMatches inferExpr matches@(m0 : _) = do
  let nArgs = length (matchPats m0)
  if nArgs == 0
    then do
      (firstMatch, ty0, cts0) <- inferZeroArgMatch inferExpr m0
      restResults <- mapM (unifyMatchRhs inferExpr ty0) (drop 1 matches)
      let restMatches = map fst restResults
          restCts = foldMap snd restResults
      pure (firstMatch : restMatches, ty0, cts0 <> restCts)
    else do
      argTys <- mapM (const freshMetaTv) [1 .. nArgs]
      resTy <- freshMetaTv
      results <- mapM (tcMatchEquation argTys resTy) matches
      let matches' = map fst results
          allCts = foldMap snd results
      pure (matches', foldr TcFunTy resTy argTys, allCts)

inferZeroArgMatch :: InferExpr -> Match -> TcM (Match, TcType, WantedConstraints)
inferZeroArgMatch inferExpr match = do
  (rhs', ty, cts) <- inferRhsWithLocals inferExpr (matchRhs match)
  pure (match {matchRhs = rhs'}, ty, cts)

tcMatchEquation :: [TcType] -> TcType -> Match -> TcM (Match, WantedConstraints)
tcMatchEquation argTys resTy match = do
  let pats = matchPats match
      matchSpan = knownSourceSpan (matchSourceSpan match)
  when (length pats > length argTys) $
    abortTc ("internal type checker error: equation with " <> show (length pats) <> " patterns checked against " <> show (length argTys) <> " argument types")
  pushTcLevel $ do
    patCheck <- checkFunctionPatterns matchSpan (zip pats argTys)
    -- The right-hand side gets the expected result type, as a top-level
    -- equation does. A case branch that a constructor context refines then
    -- does not fix the type of the other branches.
    (rhs', rhsTy, rhsCts) <- withPatternScope patCheck (checkRhs resTy (matchRhs match))
    let rhsLocation = (<|>) (rhsSourceSpan (matchRhs match)) matchSpan
        pats' = map (annotatePatternBindings (pcBindings patCheck)) (pcPatterns patCheck)
    resCt <- wantedEq rhsLocation rhsTy resTy
    remainingCts <- solvePatternBranch rhsLocation patCheck (rhsCts <> simpleWanted resCt)
    pure (match {matchPats = pats', matchRhs = annotateRhsCast resTy (ctEvVar resCt) rhs'}, remainingCts)

unifyMatchRhs :: InferExpr -> TcType -> Match -> TcM (Match, WantedConstraints)
unifyMatchRhs inferExpr expectedTy match = do
  (rhs', rhsTy, rhsCts) <- inferRhsWithLocals inferExpr (matchRhs match)
  let rhsLocation = (<|>) (rhsSourceSpan (matchRhs match)) (knownSourceSpan (matchSourceSpan match))
  eqCt <- wantedEq rhsLocation rhsTy expectedTy
  pure (match {matchRhs = rhs'}, rhsCts <> simpleWanted eqCt)

rhsSourceSpan :: Rhs body -> Maybe SourceSpan
rhsSourceSpan rhs =
  case rhs of
    UnguardedRhs annotations _ _ _ -> knownSourceSpan annotations
    GuardedRhss annotations _ _ _ -> knownSourceSpan annotations
