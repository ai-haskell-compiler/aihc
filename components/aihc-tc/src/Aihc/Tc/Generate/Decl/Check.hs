{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The check of the value declarations of a module body.
module Aihc.Tc.Generate.Decl.Check
  ( tcModuleBody,
  )
where

import Aihc.Tc.Annotations
  ( TcAnnotation (..),
    TcDerivedInstance (..),
    TcDictBinderAnnotation (..),
    TcInstanceAnnotation (..),
    TcInstanceMethodAnnotation (..),
    renderTcType,
  )
import Aihc.Tc.Constraint
import Aihc.Tc.Deriving.Context (typeTyVars)
import Aihc.Tc.Env (ClassInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generalize (GroupQuantification (..), collectMetaVars, generalizeAndCommit, generalizeAndCommitWithInterior, generalizeGroupAndCommit, predMetaVars, reachableMetaVars)
import Aihc.Tc.Generate.Bind (annotateRecursiveTermOccurrences, checkPatternBinding, freeVarsDecl, freeVarsMatch, inferRhsWithLocals, replaceFunctionDeclMatches)
import Aihc.Tc.Generate.Decl.Common (CheckedSig (..), PendingModule (..), TcBindingResult (..), TcDeclGroupResult (..), atDecl, checkInstanceHeadTypes, defaultMethodName, makeInstanceTyVarEnv, missingTypeInfo, orderTyVarsByKind, patSynRecordFields, patternBindingName, patternBindingResultName, patternSpan, peelDeclSpan, valueDeclBinderName, zonkPredWithDefaultKinds)
import Aihc.Tc.Generate.Decl.KindScheme (generalizeSchemeKinds)
import Aihc.Tc.Generate.Decl.Instance (annotateInstanceDeclTc, annotateInstanceDeclWithPlan, methodExpectedScheme)
import Aihc.Tc.Generate.Decl.Function (dropSchemeTypePatterns, generalizableResidualContexts, generalizableResidualPreds, reportPartialSigPred, restrictedResidualContexts, restrictedResidualPreds, rhsExprSpan, sameCtPred, solveBodyConstraintsWithOpenType, tcFunctionWithSig, tcMatchEquation)
import Aihc.Tc.Generate.Decl.PatSyn (tcPatSynDecl)
import Aihc.Tc.Generate.Expr (checkExpr, inferExpr)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Instantiate (Instantiation (..), instantiate, instantiateWithArgs)
import Aihc.Tc.Kind (TvKindEnv, checkRuntimeType, checkSurfaceType, explicitForallNames, freeTypeVars, instanceHeadArguments, scopedSigTyVars, sigToScheme, substituteAvoidingCapture, substitutePredAvoidingCapture, surfaceContextToPreds, surfaceTypeSpan, tcTypeKind, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), solveInferredWanteds, solveWanteds, solveWithImpls)
import Aihc.Tc.Solve.Defaulting (defaultAmbiguousMetas)
import Aihc.Tc.Solve.Dict (isDefaultedImplicitParam, reportUnsolvedDict)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax
  ( noSourceSpan,
    SourceSpan,
    ClassDecl (..),
    ClassDeclItem (..),
    Decl (..),
    Expr (..),
    Extension (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Match (..),
    MatchHeadForm (..),
    Module (..),
    Name (..),
    PatSynDecl (..),
    Pattern (..),
    Rhs (..),
    RuleBinder (..),
    RuleDecl (..),
    TyVarBinder (..),
    Type (..),
    UnqualifiedName (..),
    ValueDecl (..),
    knownSourceSpan,
    binderHeadName,
    instanceHeadName,
    nameText,
    peelDeclSourceSpan,
    tyVarBinderKind,
    tyVarBinderName,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.Syntax.Traverse (collectTcTypes)
import Aihc.Tc.TypeScheme (equivalentTypeSchemes, schemeToType, typeSchemeFromType)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (defaultPredKinds, defaultTypeKinds, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, unless, when, zipWithM)
import Data.Containers.ListUtils (nubOrd)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (find, nub, nubBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

tcModuleBody :: [Extension] -> [GlobalName] -> Map Entity CheckedSig -> Module -> TcM PendingModule
tcModuleBody extensions visibleTerms schemes m = withVisibleTerms (map EntityGlobal visibleTerms) $ do
  declaredDefaults <- moduleDefaultTypes (moduleDecls m)
  localDefaultTypes (OverloadedStrings `elem` extensions) (ExtendedDefaultRules `elem` extensions) declaredDefaults (tcModuleBodyWithDefaults schemes m)

-- | The candidate types of the module @default@ declaration.
--
-- A module without the declaration gives 'Nothing', and defaulting then uses
-- the Haskell 2010 standard list. @default ()@ gives @Just []@ and turns
-- defaulting off. A later declaration replaces an earlier one, as GHC
-- permits only one for each module.
moduleDefaultTypes :: [Decl] -> TcM (Maybe [TcType])
moduleDefaultTypes decls =
  case [tys | decl <- decls, DeclDefault tys <- [peelDeclSourceSpan decl]] of
    [] -> pure Nothing
    groups -> Just <$> mapM checkDefaultType (last groups)
  where
    checkDefaultType ty = do
      kinds <- getKinds
      checkSurfaceType Map.empty ty (typeKind kinds)

tcModuleBodyWithDefaults :: Map Entity CheckedSig -> Module -> TcM PendingModule
tcModuleBodyWithDefaults schemes m = do
  -- Phase 3: group and type-check value bindings using signatures.
  let sourceGroups = zip [0 :: Int ..] (groupValueDecls (moduleDecls m))
  grouped <- sortDeclGroups schemes sourceGroups
  -- Each binding group starts with empty solver caches, as each declaration
  -- does in 'atDecl'. A cached dictionary is a term that the new evidence
  -- shares. If the cache stays from one group to the next, the evidence of
  -- a later group can share terms many times over. A walk of such evidence
  -- then visits each shared term again, and its cost becomes exponential.
  groupResults <- concat <$> mapM (\group -> resetFunDepFuel >> tcDeclComponent schemes group) grouped
  let valueResults = concatMap tcGroupBindingResults groupResults
      checkedGroups =
        Map.fromList
          [ (tcGroupId result, decls)
          | result <- groupResults,
            Just decls <- [tcGroupAnnotatedDecls result]
          ]
      valueAnnotatedModule =
        m {moduleDecls = concatMap (renderCheckedGroup checkedGroups) sourceGroups}
  -- Phase 4: type-check instance method bodies. They are not top-level
  -- value bindings, but their occurrences still need the same instantiation
  -- and evidence records as ordinary expressions.
  classDecls <- mapM (atDecl tcClassDeclBodies) (moduleDecls valueAnnotatedModule)
  instanceHeaders <- mapM (atDecl (annotateInstanceHeaderTc (resolvedModuleOrigin m) False)) classDecls
  instanceDecls <- mapM (atDecl tcInstanceDeclBodies) instanceHeaders
  -- Rewrite rules come last: both sides of a rule are expressions over the
  -- generalized types of the values above.
  ruleDecls <- mapM (atDecl tcRulesDecl) instanceDecls
  hadDeferredCts <- not . null <$> getTopLevelDeferredCts
  solveTopLevelDeferredCts
  -- The end of the module can fix the type of a restricted binding. A use
  -- in another module reads the type from the environment.
  when hadDeferredCts $ mapM_ (zonkGlobalTermBinder . tbKey) valueResults
  valueResults' <- mapM (\result -> (\ty -> result {tbType = ty}) <$> zonkType (tbType result)) valueResults
  when hadDeferredCts $ rejectEscapingRigidVariables sourceGroups groupResults
  let pendingModule = valueAnnotatedModule {moduleDecls = ruleDecls}
  -- Phase 5: reject source top-level values whose finalized types are
  -- unlifted. Generated declarations without source spans are permitted so
  -- downstream passes can introduce internal unlifted bindings.
  checkTopLevelUnliftedBindings sourceGroups groupResults
  checkMissingSignatures schemes sourceGroups groupResults
  pure (PendingModule pendingModule valueResults')

-- | Check the rules of a @RULES@ pragma. Any other declaration is left alone.
tcRulesDecl :: Decl -> TcM Decl
tcRulesDecl decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann <$> tcRulesDecl inner
    DeclTc ann inner -> DeclTc ann <$> tcRulesDecl inner
    DeclError ann inner -> DeclError ann <$> tcRulesDecl inner
    DeclRules rules -> DeclRules <$> mapM tcRuleDecl rules
    _ -> pure decl

-- | Check one rewrite rule.
--
-- The type variables of a leading @forall@ are skolems in scope over the
-- binder types and both sides. Each pattern variable is a monomorphic
-- binder at its signature, or at a fresh meta-variable that the sides
-- determine. The left-hand side is inferred and the right-hand side is
-- checked against its type, so that both sides agree. What the sides leave
-- open is then generalized as a top-level binding would be: the rule's
-- annotation is the type of the function from the pattern variables to
-- the sides, closed over its type variables and residual constraints, so a
-- consumer finds the type binders, the dictionary binders and the binder
-- types in that one type. A rule with a type error keeps its source form.
--
-- An occurrence on the left-hand side can have a type that the type of the
-- rule does not mention. An example is the intermediate type of
-- @re (re s)@ for @re :: Box u a -> Box v a@. As GHC does, the rule
-- quantifies such a type variable too, so that the rule matches at each
-- intermediate type. The matcher finds the type in the type arguments of
-- the occurrence. A type that only the right-hand side mentions is not
-- quantified, because a match cannot find it.
tcRuleDecl :: RuleDecl -> TcM RuleDecl
tcRuleDecl rule = withAmbientSpan sp $ pushTcLevel $ do
  kinds <- getKinds
  typeBinders <- foldM (ruleTypeBinder kinds) [] (ruleTypeBinders rule)
  let scope = Map.fromList [(tvName tv, (tv, tvKind tv)) | tv <- typeBinders]
  withImpliedScopedTyVars scope $ do
    -- A type variable that a binder signature mentions and that no
    -- @forall@ binds is bound by the signature, as in a pattern signature,
    -- and scopes over the whole rule: the @g@ of @forall (o :: Star g i a
    -- b). traversed__ o = wander traverse o :: Star g i (f a) (f b)@.
    scopedBefore <- getScopedTyVars
    let signatureNames = nub (concatMap freeTypeVars (mapMaybe ruleBinderType (ruleBinders rule)))
    signatureTyVars <- mapM bindPatternTyVar (filter (`Map.notMember` scopedBefore) signatureNames)
    withPatternTyVars signatureTyVars $ do
      binders <- forM (ruleBinders rule) $ \binder -> do
        ty <- case ruleBinderType binder of
          Nothing -> freshMetaTv
          Just sig -> do
            scoped <- getScopedTyVars
            checkRuntimeType scoped sig
        pure (binder, ty)
      let ruleTypeOf lhsTy = foldr (TcFunTy . snd) lhsTy binders
      ((lhs', lhsTy, rhs', residualPreds), failed) <-
        withErrorTracking $
          withRuleBinders binders $ do
            (lhs', lhsTy, lhsCts) <- inferExpr (ruleLhs rule)
            (rhs', rhsTy, rhsCts) <- checkExpr lhsTy (ruleRhs rule)
            -- The check pushes the type into a lambda or a case; any other
            -- right-hand side comes back with its own type, which the two
            -- sides of a rule must share.
            sidesEv <- freshEvVar
            let sidesCt =
                  mkWantedEqCt
                    TypeTrace {typeTraceType = rhsTy, typeTraceRole = ActualType, typeTraceOrigin = ExpressionTypeOrigin sp}
                    TypeTrace {typeTraceType = lhsTy, typeTraceRole = ExpectedType, typeTraceOrigin = ExpressionTypeOrigin sp}
                    sidesEv
                    (UnifyOrigin sp)
                    sp
            solveResult <- solveWanteds (lhsCts <> rhsCts <> simpleWanted sidesCt)
            -- GHC quantifies a rule over an equality that the sides leave
            -- open, as in @PrimSize a ~ PrimSize b@. A rule type here holds
            -- dictionary binders only, so such a rule keeps its source form
            -- and reports nothing: the rule cannot rewrite, but the program
            -- is still correct.
            --
            -- GHC also quantifies a rule over a class constraint of the
            -- left-hand side that no instance solves, as in
            -- @Indexable Int64 (Indexed Int)@. No program can supply that
            -- dictionary, so the rule never rewrites. Such a rule also keeps
            -- its source form and reports nothing.
            residualCts <- mapM zonkCt (srResidual solveResult <> inertDicts (srInerts solveResult))
            let leavesEquality = any (isEqualityPred . ctPred) residualCts
            lhsPreds <- mapM (zonkPredWithDefaultKinds . ctPred) (wcSimple lhsCts)
            let leavesConcreteDictionary = any (\ct -> isConcreteClassPred (ctPred ct) && ctPred ct `elem` lhsPreds) residualCts
            residualPreds <-
              if leavesEquality || leavesConcreteDictionary
                then pure Nothing
                else Just <$> generalizableResidualPreds (ruleTypeOf lhsTy) solveResult
            pure (lhs', lhsTy, rhs', residualPreds)
      case residualPreds of
        Nothing -> pure rule
        Just residualPreds'
          | failed -> pure rule
          | otherwise -> do
              let interior = collectTcTypes lhs'
              NestedScheme _ inferred specified predicates body <- generalizeAndCommitWithInterior interior (ruleTypeOf lhsTy) residualPreds'
              -- A binder signature can give a variable a kind that mentions a
              -- generalized kind variable, as @m@ in @forall (x :: T m). ...@
              -- with @T (m :: M s)@. Put each variable after the variables
              -- that its kind mentions. The kinds must be zonked first, because
              -- the generalization wrote the kind metas only now.
              quantified <- forM (typeBinders <> inferred <> specified) $ \tyVar ->
                (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)
              let closed = schemeToType (Scheme [] (orderTyVarsByKind quantified) predicates body)
              binders' <- forM binders $ \(binder, ty) ->
                pure binder {ruleBinderTc = Just ty}
              pure
                rule
                  { ruleTc = Just closed,
                    ruleBinders = binders',
                    ruleLhs = lhs',
                    ruleRhs = rhs'
                  }
  where
    sp = knownSourceSpan (ruleSourceSpan rule)

    isConcreteClassPred predicate = case predicate of
      ClassPred _ arguments ->
        null (predMetaVars predicate)
          && all (null . typeTyVars) arguments
          && not (isDefaultedImplicitParam predicate)
      _ -> False

    zonkCt ct = do
      predicate <- zonkPredWithDefaultKinds (ctPred ct)
      pure ct {ctPred = predicate}

    withRuleBinders binders action =
      foldr (\(binder, ty) -> extendResolvedTermEnv (ruleBinderName binder) (TcMonoIdBinder ty)) action binders

    -- A type binder is a skolem at the kind its signature gives it, or at
    -- kind Type. The kind may name an earlier binder.
    ruleTypeBinder kinds bound binder = do
      kind <- case tyVarBinderKind binder of
        Nothing -> pure (typeKind kinds)
        Just kindSyntax ->
          checkSurfaceType (Map.fromList [(tvName tv, (tv, tvKind tv)) | tv <- bound]) kindSyntax (typeKind kinds)
      skolem <- freshSkolemTvOfKind (tyVarBinderName binder) kind
      pure (bound <> [skolem])

-- | Report a rigid type variable in the type of a restricted top-level
-- binding.
--
-- The monomorphism restriction leaves open meta variables in the type of
-- such a binding, and a later use fixes them. In @w = mempty@ and
-- @f :: [b] -> [b]; f y = y ++ w@, the use in @f@ gives @w@ the type
-- @[b]@. The variable @b@ has the scope of @f@ only. The level of a
-- top-level skolem is not recorded (see 'setSkolemLevel'), thus this check
-- reads the final types. It reads only a type that was open after its group.
rejectEscapingRigidVariables :: [(Int, DeclGroup)] -> [TcDeclGroupResult] -> TcM ()
rejectEscapingRigidVariables sourceGroups results =
  forM_ results $ \result -> do
    -- A pattern binding also gives a result for its full pattern. That
    -- result is not a binder.
    let open = [binding | binding <- tcGroupBindingResults result, tbDisplayName binding /= "<pattern>", not (null (collectMetaVars (tbType binding)))]
    types <- mapM (zonkType . tbType) open
    case [(tbDisplayName binding, variable) | (binding, ty) <- zip open types, variable <- take 1 (typeTyVars ty)] of
      (name, variable) : _ ->
        emitError
          (declGroupSourceSpan =<< Map.lookup (tcGroupId result) groupsById)
          (OtherError ("the type variable " <> T.unpack (tvName variable) <> " escapes its scope into the type of " <> T.unpack name))
      [] -> pure ()
  where
    groupsById = Map.fromList sourceGroups

checkTopLevelUnliftedBindings :: [(Int, DeclGroup)] -> [TcDeclGroupResult] -> TcM ()
checkTopLevelUnliftedBindings sourceGroups results =
  forM_ results $ \result ->
    case Map.lookup (tcGroupId result) groupsById of
      Just group
        | not (isPatSynGroup group),
          Just sourceSpan <- declGroupSourceSpan group ->
            forM_ (tcGroupBindingResults result) $ \binding -> do
              kind <- tcTypeKind (tbType binding)
              when (isUnliftedKind kind) $
                emitError (Just sourceSpan) (TopLevelUnliftedBinding (tbDisplayName binding) (tbType binding))
      _ -> pure ()
  where
    groupsById = Map.fromList sourceGroups
    -- A pattern synonym binds no value of its own type. Its builder takes
    -- a unit when its type is unlifted (see 'tcPatSynDecl').
    isPatSynGroup group =
      case group of
        SingleDecl decl | DeclPatSyn {} <- peelDeclSourceSpan decl -> True
        _ -> False
    isUnliftedKind kind =
      case runtimeRepFromKind kind of
        Right (BoxedRep Lifted) -> False
        Right _ -> True
        Left _ -> False

-- | Warn about each source top-level value that has no type signature, as
-- @-Wmissing-signatures@ of GHC does. The warning gives the inferred type.
-- A pattern synonym has its own flag in GHC, and a declaration that the
-- compiler made has no span. Neither gets a warning.
checkMissingSignatures :: Map Entity CheckedSig -> [(Int, DeclGroup)] -> [TcDeclGroupResult] -> TcM ()
checkMissingSignatures sigs sourceGroups results =
  forM_ results $ \result ->
    case Map.lookup (tcGroupId result) groupsById of
      Just group
        | not (isPatSynGroup group),
          Just sourceSpan <- declGroupSourceSpan group ->
            forM_ (tcGroupBindingResults result) $ \binding ->
              -- A pattern binding also gives a result for its full
              -- pattern. That result is not a binder.
              unless (Map.member (tbKey binding) sigs || tbDisplayName binding == "<pattern>") $ do
                ty <- zonkType (tbType binding)
                emitWarning (Just "missing-signatures") (Just sourceSpan) (MissingTopLevelSignature (tbDisplayName binding) ty)
      _ -> pure ()
  where
    groupsById = Map.fromList sourceGroups
    isPatSynGroup group =
      case group of
        SingleDecl decl | DeclPatSyn {} <- peelDeclSourceSpan decl -> True
        _ -> False

declGroupSourceSpan :: DeclGroup -> Maybe SourceSpan
declGroupSourceSpan group =
  case group of
    SingleDecl decl -> peelDeclSpan decl
    MergedFunctionBind sourceSpan _ _ _ -> sourceSpan

renderCheckedGroup :: Map Int [Decl] -> (Int, DeclGroup) -> [Decl]
renderCheckedGroup checkedGroups (groupId, group) =
  fromMaybe (renderDeclGroup group) (Map.lookup groupId checkedGroups)

annotateInstanceHeaderTc :: TcModuleIdentity -> Bool -> Decl -> TcM Decl
annotateInstanceHeaderTc origin derived decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann <$> annotateInstanceHeaderTc origin derived inner
    DeclTc info inner -> DeclTc info <$> annotateInstanceHeaderTc origin derived inner
    DeclError err inner -> DeclError err <$> annotateInstanceHeaderTc origin derived inner
    DeclInstance instanceDecl ->
      case instanceDeclDerived instanceDecl of
        -- A generated instance that reuses another instance needs its plan
        -- to prove the casts of its methods.
        Just TcDerivedInstance {tcDerivedCoercedPlan = Just plan} -> annotateInstanceDeclWithPlan origin True (Just plan) instanceDecl
        Just _ -> annotateInstanceDeclTc origin True instanceDecl
        Nothing -> annotateInstanceDeclTc origin derived instanceDecl
    _ -> pure decl

tcClassDeclBodies :: Decl -> TcM Decl
tcClassDeclBodies (DeclSourceSpan ann inner) =
  DeclSourceSpan ann <$> tcClassDeclBodies inner
tcClassDeclBodies (DeclTc info inner) =
  DeclTc info <$> tcClassDeclBodies inner
tcClassDeclBodies (DeclError err inner) =
  DeclError err <$> tcClassDeclBodies inner
tcClassDeclBodies (DeclClass classDecl) = do
  let classBinder = binderHeadName (classDeclHead classDecl)
  classInfo <- lookupDeclaredClass classBinder
  case classInfo of
    Nothing -> missingTypeInfo ("class " <> T.unpack (unqualifiedNameText classBinder))
    Just info -> do
      items <- mapM (tcClassDefaultBody (ciTyCon info)) (classDeclItems classDecl)
      pure (DeclClass (classDecl {classDeclItems = items}))
tcClassDeclBodies decl = pure decl

tcClassDefaultBody :: TyCon -> ClassDeclItem -> TcM ClassDeclItem
tcClassDefaultBody classTyCon item =
  case item of
    ClassItemSourceSpan ann inner -> ClassItemSourceSpan ann <$> tcClassDefaultBody classTyCon inner
    ClassItemError ann inner -> ClassItemError ann <$> tcClassDefaultBody classTyCon inner
    ClassItemDefault tc valueDecl -> do
      checked <- tcClassDefaultValue classTyCon valueDecl
      pure (ClassItemDefault tc checked)
    _ -> pure item

tcClassDefaultValue :: TyCon -> ValueDecl -> TcM ValueDecl
tcClassDefaultValue classTyCon valueDecl =
  case valueDeclBinderName valueDecl of
    Nothing -> pure valueDecl
    Just (methodName, _) -> do
      binder <- lookupTermKey (tyConMemberTermKey classTyCon (defaultMethodName methodName))
      case binder of
        Just (TcIdBinder (ForAll methodTyVars givens methodTy) _) -> do
          classVariables <- maybe [] ciTyVars <$> lookupClass classTyCon
          recordMatchSkolems [variable | variable <- methodTyVars, tvUnique variable `elem` map tvUnique classVariables]
          case valueDecl of
            FunctionBind name matches -> do
              (argumentTypes, resultType, arityMatches, arityCts) <- splitMatchType methodTy matches
              -- The class and the default signature give the givens of the
              -- body. A pattern-match implication inside the body can then
              -- discharge a wanted against them, as in an instance method.
              results <-
                withScopedTyVars (tyVarScope methodTyVars) $
                  withGivenPredicates givens $
                    mapM (tcMatchEquation Nothing argumentTypes resultType) arityMatches
              solveInstanceBodyConstraints givens (simpleWanteds arityCts : map snd results)
              pure (FunctionBind name (map fst results))
            PatternBind annotations pattern' rhs -> do
              results <-
                withScopedTyVars (tyVarScope methodTyVars) $
                  withGivenPredicates givens $
                    mapM (tcMatchEquation Nothing [] methodTy) [zeroArgMatch (patternSpan pattern') rhs]
              solveInstanceBodyConstraints givens (map snd results)
              case results of
                [(match, _)] -> pure (PatternBind annotations pattern' (matchRhs match))
                _ -> pure valueDecl
        _ -> missingTypeInfo ("class default method " <> T.unpack methodName)

tcInstanceDeclBodies :: Decl -> TcM Decl
tcInstanceDeclBodies (DeclInstance instanceDecl)
  | Just annotation <- instanceDeclTc instanceDecl = do
      let classNameText = tyConName (tcInstanceClassTyCon annotation)
          headTys = tcInstanceHeadTypes annotation
      let givens = map tcDictBinderPred (tcInstanceContextDicts annotation)
      classInfo <- lookupClass (tcInstanceClassTyCon annotation) >>= maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure
      recordMatchSkolems (tcInstanceTyVars annotation)
      schemes <- freshMethodSchemes classInfo headTys
      -- The kind generalization gives a name such as @k1@ to each kind
      -- variable that it adds. The source does not have these variables, so
      -- their names must not capture a @k1@ of a method signature.
      let sourceNames =
            map tyVarBinderName (instanceDeclForall instanceDecl)
              <> concatMap freeTypeVars (instanceDeclHead instanceDecl : instanceDeclContext instanceDecl)
          instanceScope = tyVarScope (filter ((`elem` sourceNames) . tvName) (tcInstanceTyVars annotation))
          -- A generated body can name the variables of the instance head in
          -- each language edition.
          inScope
            | isJust (instanceDeclDerived instanceDecl) = withImpliedScopedTyVars instanceScope
            | otherwise = withScopedTyVars instanceScope
      items <-
        inScope $
          mapM (tcInstanceItemBody instanceScope schemes givens (instanceMethodSignatures (instanceDeclItems instanceDecl))) (instanceDeclItems instanceDecl)
      pure (DeclInstance (instanceDecl {instanceDeclItems = items}))
tcInstanceDeclBodies (DeclTc info inner) = DeclTc info <$> tcInstanceDeclBodies inner
tcInstanceDeclBodies (DeclSourceSpan ann inner) = DeclSourceSpan ann <$> tcInstanceDeclBodies inner
tcInstanceDeclBodies (DeclInstance instanceDecl) =
  case (instanceHeadName (instanceDeclHead instanceDecl), instanceHeadArguments (instanceDeclHead instanceDecl)) of
    -- An instance of a nullary class has no head types and still needs to be
    -- registered and annotated: the FC desugarer refuses an instance
    -- declaration that carries no type-checker annotation.
    (Nothing, _) -> pure (DeclInstance instanceDecl)
    (Just className, headArgTypes) -> do
      let classNameText = nameText className
      (_, tvEnv) <- makeInstanceTyVarEnv instanceDecl headArgTypes
      rawHeadTys <- checkInstanceHeadTypes className tvEnv headArgTypes
      rawGivens <- surfaceContextToPreds tvEnv (instanceDeclContext instanceDecl)
      headTys <- mapM defaultTypeKinds rawHeadTys
      givens <- mapM defaultPredKinds rawGivens
      classInfo <- lookupClassNamed className >>= maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure
      recordMatchSkolems (map fst (Map.elems tvEnv))
      schemes <- freshMethodSchemes classInfo headTys
      items <-
        withScopedTyVars tvEnv $
          mapM (tcInstanceItemBody tvEnv schemes givens (instanceMethodSignatures (instanceDeclItems instanceDecl))) (instanceDeclItems instanceDecl)
      pure (DeclInstance (instanceDecl {instanceDeclItems = items}))
tcInstanceDeclBodies decl =
  pure decl

-- | The scope of type variables that keep their source names, for an
-- instance head or a class head.
tyVarScope :: [TyVarId] -> Map Text (TyVarId, TcType)
tyVarScope tyVars = Map.fromList [(tvName tyVar, (tyVar, tvKind tyVar)) | tyVar <- tyVars]

-- | Zonk the kinds of the binders of a type scheme.
zonkSchemeKinds :: TypeScheme -> TcM TypeScheme
zonkSchemeKinds (Scheme inferred specified predicates body) =
  -- The body and the predicates keep the kind arguments of their
  -- poly-kinded constructors, as the kind @z@ of @D \@z k q@. The kind
  -- check solves them to binders, thus they are zonked too, and the
  -- instantiation replaces them.
  Scheme <$> mapM zonkBinder inferred <*> mapM zonkBinder specified <*> mapM zonkPredWithDefaultKinds predicates <*> zonkType body
  where
    zonkBinder tyVar = do
      kind <- zonkKind (tvKind tyVar)
      pure (setTyVarKind kind tyVar)

instanceMethodSignatures :: [InstanceDeclItem] -> Map Text Type
instanceMethodSignatures = Map.fromList . concatMap collect
  where
    collect (InstanceItemSourceSpan _ inner) = collect inner
    collect (InstanceItemError _ inner) = collect inner
    collect (InstanceItemTypeSig names ty) = [(unqualifiedNameText name, ty) | name <- names]
    collect _ = []

-- | Check the instance signature against the class method type.
-- Explicit type variables keep their source names in the method body.
-- The type variables of the instance head scope over the signature also
-- without ScopedTypeVariables, as in GHC. Thus the @m@ of
-- @left :: MSF m a b -> ...@ in @instance Monad m => ArrowChoice (MSF m)@
-- is the @m@ of the instance context.
instanceMethodScope :: Map Text (TyVarId, TcType) -> Map Text Type -> Text -> [Pred] -> TypeScheme -> [Match] -> TcM TvKindEnv
instanceMethodScope instanceScope signatures name givens (ForAll _ predicates expected) matches =
  case Map.lookup name signatures of
    Nothing -> pure Map.empty
    Just signature -> do
      -- The signature is complete, thus its open kinds are kind variables.
      -- The body must not solve them. With an open kind @k@ of @bs@, the
      -- kind check of a match on @bs ~ '[]@ is not complete, and @Fmap ff
      -- bs@ does not reduce.
      scheme <- generalizeSchemeKinds False =<< withImpliedScopedTyVars instanceScope (sigToScheme signature)
      let ForAll variables signaturePredicates signatureType = scheme
      withScopedTyVars (scopedSigTyVars (explicitForallNames signature) variables) $ do
        (arguments, result, arityMatches, arityCts) <- splitMatchType signatureType matches
        checked <- withGivenPredicates (givens <> signaturePredicates) (mapM (tcMatchEquation Nothing arguments result) arityMatches)
        solveInstanceBodyConstraints (givens <> signaturePredicates) (simpleWanteds arityCts : map snd checked)
      -- The kind of a binder without a kind annotation is a meta variable,
      -- which the kind check of the signature can solve to a kind with
      -- another binder. In @forall z (k :: z -> Type) q. D k q -> Maybe
      -- ()@, the kind of @q@ is then @z -> Type@. The instantiation must
      -- replace that @z@ too, thus it needs the zonked kinds.
      instantiated <- instantiateWithArgs =<< zonkSchemeKinds scheme
      let newSigWanted = newWanted (SigOrigin span') span'
          span' = surfaceTypeSpan signature
      equality <- newSigWanted (EqPred (instType instantiated) expected)
      constraints <- mapM newSigWanted (instPreds instantiated)
      solveBodyConstraintsWithGivens (givens <> predicates) (simpleWanteds (equality : constraints))
      arguments <- mapM zonkType (instTypeArgs instantiated)
      -- A variable that the signature type and context do not mention
      -- cannot become another type. The type of an arrow does not keep its
      -- multiplicity, so the @m@ of @op :: forall a m. f a %m-> f a@ is
      -- such a variable. Its argument stays an unsolved meta, and the
      -- variable is still polymorphic.
      let unmentioned variable =
            not (typeMentionsTyVar variable signatureType || any (predicateMentionsTyVar variable) signaturePredicates)
          explicit variable = tvName variable `elem` explicitForallNames signature
      forM_ (zip variables arguments) $ \(variable, argument) ->
        when (explicit variable && not (unmentioned variable)) $
          case argument of
            TcTyVar _ -> pure ()
            _ -> emitError span' (OtherError "an explicit instance signature variable must remain polymorphic")
      pure
        ( Map.fromList
            [ (tvName variable, (scoped, tvKind scoped))
            | (variable, argument) <- zip variables arguments,
              explicit variable,
              scoped <- case argument of
                TcTyVar tyVar -> [tyVar]
                _ | unmentioned variable -> [variable]
                _ -> []
            ]
        )

-- | Check one method binding of an instance. The expected types come from
-- 'freshMethodSchemes', so the equations of one method that the source
-- splits over several items share one type.
tcInstanceItemBody :: Map Text (TyVarId, TcType) -> Map Text TypeScheme -> [Pred] -> Map Text Type -> InstanceDeclItem -> TcM InstanceDeclItem
tcInstanceItemBody instanceScope schemes givens signatures item =
  case item of
    InstanceItemSourceSpan ann inner ->
      InstanceItemSourceSpan ann <$> tcInstanceItemBody instanceScope schemes givens signatures inner
    InstanceItemError err inner ->
      InstanceItemError err <$> tcInstanceItemBody instanceScope schemes givens signatures inner
    InstanceItemBind _ (FunctionBind name matchesWithTypeArguments) -> do
      scheme <- instanceMethodScheme schemes (unqualifiedNameText name)
      let ForAll methodTyVars methodGivens methodTy = scheme
      -- A method can have required type arguments. Its equations give a
      -- pattern for each, as the equations of a function do.
      (matches, matchAliases) <- dropSchemeTypePatterns (typeSchemeSpecified scheme) matchesWithTypeArguments
      scope <- instanceMethodScope instanceScope signatures (unqualifiedNameText name) givens scheme matches
      (results, failed) <-
        withErrorTracking $ withScopedTyVars scope $ do
          (argTys, resTy, arityMatches, arityCts) <- splitMatchType methodTy matches
          -- The instance context and the method's own context are givens for
          -- the body, so a pattern-match implication inside it can discharge
          -- a wanted against them.
          results <-
            withGivenPredicates (givens <> methodGivens) $
              zipWithM
                (\aliases -> withTypePatternAliases methodTyVars aliases . tcMatchEquation Nothing argTys resTy)
                matchAliases
                arityMatches
          solveInstanceBodyConstraints (givens <> methodGivens) (simpleWanteds arityCts : map snd results)
          pure results
      -- A body with a type error keeps pending annotations that have no
      -- evidence. Keep the unchecked body so finalization does not abort.
      if failed
        then pure item
        else do
          let methodName = unqualifiedNameText name
              checkedType = foldr TcForAllTy (qualifiedType methodGivens methodTy) methodTyVars
              methodInfo = TcInstanceMethodAnnotation methodName checkedType
          pure (InstanceItemBind (Just methodInfo) (FunctionBind name (map fst results)))
    InstanceItemBind _ (PatternBind mult pat rhs) ->
      case patternBindingName pat of
        Just (methodName, _) -> do
          scheme <- instanceMethodScheme schemes methodName
          let ForAll methodTyVars methodGivens methodTy = scheme
          scope <- instanceMethodScope instanceScope signatures methodName givens scheme [zeroArgMatch (patternSpan pat) rhs]
          (results, failed) <-
            withErrorTracking $ withScopedTyVars scope $ do
              results <- withGivenPredicates (givens <> methodGivens) (mapM (tcMatchEquation Nothing [] methodTy) [zeroArgMatch (patternSpan pat) rhs])
              solveInstanceBodyConstraints (givens <> methodGivens) (map snd results)
              pure results
          case results of
            [(match, _)]
              | not failed ->
                  let checkedType = foldr TcForAllTy (qualifiedType methodGivens methodTy) methodTyVars
                      methodInfo = TcInstanceMethodAnnotation methodName checkedType
                   in pure (InstanceItemBind (Just methodInfo) (PatternBind mult pat (matchRhs match)))
            _ -> pure item
        Nothing -> pure item
    _ -> pure item
  where
    qualifiedType predicates ty
      | null predicates = ty
      | otherwise = TcQualTy predicates ty

solveInstanceBodyConstraints :: [Pred] -> [WantedConstraints] -> TcM ()
solveInstanceBodyConstraints givens results =
  solveBodyConstraintsWithGivens givens (mconcat results)

solveBodyConstraintsWithGivens :: [Pred] -> WantedConstraints -> TcM ()
solveBodyConstraintsWithGivens = solveBodyConstraintsWithOpenType Nothing

-- | The expected type of every method of a class at an instance head,
-- with fresh variables for the ones that stay quantified, also inside the
-- type. A class from another module numbers its variables in the run of
-- that module, so they could have the uniques of local variables of the
-- instance body.
freshMethodSchemes :: ClassInfo -> [TcType] -> TcM (Map Text TypeScheme)
freshMethodSchemes classInfo headTys =
  Map.fromList <$> mapM (\(name, _) -> (name,) <$> freshMethodScheme name) (ciMethods classInfo)
  where
    freshMethodScheme name = do
      NestedScheme _ inferred specified predicates body <- methodExpectedScheme classInfo headTys name
      (inferred', afterInferred) <- freshBinders Map.empty inferred
      (specified', substitution) <- freshBinders afterInferred specified
      predicates' <- mapM (substitutePredAvoidingCapture substitution) predicates
      body' <- substituteAvoidingCapture substitution body
      pure (Scheme inferred' specified' predicates' body')
    freshBinders substitution =
      foldM
        ( \(done, current) tyVar -> do
            fresh <- copyTyVarVisibility tyVar <$> freshSkolemTvOfKind (tvName tyVar) (applySubst current (tvKind tyVar))
            pure (done <> [fresh], Map.insert (tvUnique tyVar) (TcTyVar fresh) current)
        )
        ([], substitution)

instanceMethodScheme :: Map Text TypeScheme -> Text -> TcM TypeScheme
instanceMethodScheme schemes methodName =
  maybe (missingTypeInfo ("class method " <> T.unpack methodName)) pure (Map.lookup methodName schemes)

-- | A group of declarations that should be typechecked together.
-- Multiple FunctionBind equations for the same name are merged.
data DeclGroup
  = SingleDecl Decl
  | MergedFunctionBind (Maybe SourceSpan) UnqualifiedName [Decl] [Match]

data DeclGraphKey
  = DeclGraphBinder !Entity
  | DeclGraphSynthetic !Int
  deriving (Eq, Ord, Show)

-- | Group consecutive FunctionBind declarations with the same name.
groupValueDecls :: [Decl] -> [DeclGroup]
groupValueDecls [] = []
groupValueDecls (d : ds) = case extractFunctionBind d of
  Just (sp, name, matches) ->
    let (sameNameDecls, rest) = span (hasSameName name) ds
        groupDecls = d : sameNameDecls
        allMatches = matches ++ concatMap (maybe [] (\(_, _, ms) -> ms) . extractFunctionBind) sameNameDecls
     in MergedFunctionBind sp name groupDecls allMatches : groupValueDecls rest
  Nothing -> SingleDecl d : groupValueDecls ds

-- | Extract function bind info from a declaration.
extractFunctionBind :: Decl -> Maybe (Maybe SourceSpan, UnqualifiedName, [Match])
extractFunctionBind decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name matches) ->
      let sp = peelDeclSpan decl
       in Just (sp, name, matches)
    _ -> Nothing

-- | Check if a declaration is a FunctionBind with the given name.
hasSameName :: UnqualifiedName -> Decl -> Bool
hasSameName name d = case extractFunctionBind d of
  Just (_, n, _) -> unqualifiedNameText n == unqualifiedNameText name
  Nothing -> False

-- | Sort top-level groups so acyclic forward references are checked after
-- their dependencies have been generalized into the global environment.
sortDeclGroups :: Map Entity CheckedSig -> [(Int, DeclGroup)] -> TcM [[(Int, DeclGroup)]]
sortDeclGroups signatures groups = do
  -- A group can bind more than one name, so a dependency edge goes to the
  -- graph key of the group that binds the name, not to the name itself.
  keyed <- mapM groupNodeKeys groups
  -- A value signature supplies its type before body checks.
  -- A pattern synonym still needs its matcher and builder declarations.
  let owners = Map.fromList [(binder, nodeKey) | ((_, group), nodeKey, binders) <- keyed, binder <- binders, not (completeValueSignature group binder)]
  nodes <- mapM (declGraphNode owners) keyed
  pure (map flattenScc (stronglyConnComp nodes))
  where
    groupNodeKeys numberedGroup@(groupId, group) = do
      nodeKey <- groupKey groupId group
      binders <- declGroupBinderKeys group
      pure (numberedGroup, nodeKey, binders)
    flattenScc (AcyclicSCC group) = [group]
    flattenScc (CyclicSCC cyclicGroups) = cyclicGroups
    completeValueSignature group binder = valueGroup group && maybe False (not . checkedSigPartial) (Map.lookup binder signatures)
    valueGroup MergedFunctionBind {} = True
    valueGroup (SingleDecl declaration) = case peelDeclSourceSpan declaration of
      DeclValue {} -> True
      _ -> False

declGraphNode :: Map Entity DeclGraphKey -> ((Int, DeclGroup), DeclGraphKey, [Entity]) -> TcM ((Int, DeclGroup), DeclGraphKey, [DeclGraphKey])
declGraphNode owners (numberedGroup, nodeKey, _) = do
  freeVars <- freeVarsGroup (snd numberedGroup)
  -- A group can use many groups, as the action table of a parser that
  -- Happy makes uses each reduction. Thus, remove the duplicates with a set.
  let deps = nubOrd (mapMaybe (`Map.lookup` owners) (Set.toList freeVars))
  pure (numberedGroup, nodeKey, deps)

groupKey :: Int -> DeclGroup -> TcM DeclGraphKey
groupKey ix group = do
  keys <- declGroupBinderKeys group
  case keys of
    key : _ -> pure (DeclGraphBinder key)
    [] -> pure (DeclGraphSynthetic ix)

declGroupBinderKeys :: DeclGroup -> TcM [Entity]
declGroupBinderKeys group =
  case group of
    MergedFunctionBind _sp binder _decls _matches -> (: []) <$> resolvedUnqualifiedTermKey binder
    SingleDecl decl ->
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind binder _) -> (: []) <$> resolvedUnqualifiedTermKey binder
        DeclValue (PatternBind _ pat _) -> maybe (pure []) (fmap (: []) . resolvedUnqualifiedTermKey) (patternBinderName pat)
        -- The record fields of a pattern synonym are top-level binders of
        -- the same group, so a use of a field selector orders its group
        -- after the pattern synonym.
        DeclPatSyn patSyn -> do
          key <- resolvedUnqualifiedTermKey (patSynDeclName patSyn)
          fieldKeys <- mapM (patSynFieldTermKey key) (patSynRecordFields (patSynDeclArgs patSyn))
          pure (key : fieldKeys)
        _ -> pure []

freeVarsGroup :: DeclGroup -> TcM (Set.Set Entity)
freeVarsGroup group =
  case group of
    MergedFunctionBind _sp binder _decls matches -> do
      vars <- Set.unions <$> mapM freeVarsMatch matches
      binderKey <- resolvedUnqualifiedTermKey binder
      pure (Set.delete binderKey vars)
    SingleDecl decl -> freeVarsDecl decl

renderDeclGroup :: DeclGroup -> [Decl]
renderDeclGroup group =
  case group of
    SingleDecl decl -> [decl]
    MergedFunctionBind _ _ decls _ -> decls

replacePatternBindRhs :: Rhs Expr -> Decl -> Decl
replacePatternBindRhs rhs decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replacePatternBindRhs rhs inner)
    DeclTc ann inner -> DeclTc ann (replacePatternBindRhs rhs inner)
    DeclError ann inner -> DeclError ann (replacePatternBindRhs rhs inner)
    DeclValue (PatternBind mult pat _) -> DeclValue (PatternBind mult pat rhs)
    _ -> decl

-- | Type-check a declaration group.
tcDeclGroup :: Map Entity CheckedSig -> (Int, DeclGroup) -> TcM TcDeclGroupResult
tcDeclGroup sigs (groupId, group) =
  case group of
    SingleDecl d -> tcSingleDeclGroup sigs groupId d
    MergedFunctionBind _sp binder decls matches -> tcMergedFunctionGroup sigs groupId binder decls matches

-- | Infer functions without signatures together before generalization.
tcDeclComponent :: Map Entity CheckedSig -> [(Int, DeclGroup)] -> TcM [TcDeclGroupResult]
tcDeclComponent signatures groups = do
  keys <- concat <$> mapM (declGroupBinderKeys . snd) groups
  checkComponent (all (maybe True inferableSignature . (`Map.lookup` signatures)) keys)
  where
    -- As in GHC, a binding with a partial signature is inferred together
    -- with the other members of its group. The signature only gives the
    -- shape of the placeholder. A signature with a context or with scoped
    -- type variables is still checked alone.
    inferableSignature sig =
      checkedSigPartial sig
        && null (checkedSigScopedNames sig)
        && null (schemePreds (checkedSigScheme sig))
    schemePreds (Scheme _ _ preds _) = preds
    checkComponent canInferTogether
      | canInferTogether,
        length groups > 1,
        Just functions <- traverse componentFunction groups = pushTcLevel $ do
          -- Each body can use every member through its monomorphic placeholder.
          placeholders <- forM functions $ \(_, binder, _, _) -> do
            key <- resolvedUnqualifiedTermKey binder
            case Map.lookup key signatures of
              Nothing -> do
                ty <- freshMetaTv
                extendTermKeyEnvPermanent key (TcMonoIdBinder ty)
                pure (key, ty)
              Just sig -> do
                -- The partial signature registered a binder before the
                -- group check. The placeholder replaces it.
                adoptSignatureMetas sig
                (ty, _) <- instantiate (checkedSigScheme sig)
                replaceTermKeyEnvPermanent key (TcMonoIdBinder ty)
                pure (key, ty)
          ((inferred, predicates), failed) <- withErrorTracking $ do
            inferred <- forM (zip functions placeholders) $ \((_, _, matches, _), (_, placeholder)) -> do
              (matches', ty, constraints) <- tcMatches matches
              tie <- newWanted (LetOrigin Nothing) Nothing (EqPred placeholder ty)
              pure (matches', ty, simpleWanted tie <> constraints)
            let types = [ty | (_, ty, _) <- inferred]
                wanteds = mconcat [cts | (_, _, cts) <- inferred]
                groupType = foldr1 TcFunTy types
            -- Solve all constraints before any member becomes polymorphic.
            predicates <- groupPredicates groupType wanteds [(Map.lookup key signatures, matches) | ((_, _, matches, _), (key, _)) <- zip functions placeholders]
            pure (inferred, predicates)
          if failed
            then pure [TcDeclGroupResult groupId [] Nothing | (groupId, _) <- groups]
            else do
              schemes <- generalizeGroupAndCommit QuantifyGroupVariables [] [(ty, predicates) | (_, ty, _) <- inferred]
              let recursiveSchemes = Map.fromList (zip (map fst placeholders) schemes)
              forM (zip3 functions placeholders (zip inferred schemes)) $ \((groupId, binder, _, replaceMatches), (key, placeholder), ((matches', _, _), scheme)) -> do
                finalizeInferredTermEnvPermanent key placeholder scheme
                declarations <- annotateRecursiveTermOccurrences recursiveSchemes (replaceMatches matches')
                ty <- zonkType (schemeToType scheme)
                pure (TcDeclGroupResult groupId [TcBindingResult key (renderBinderName binder) ty] (Just declarations))
      | otherwise = mapM (\group -> withAmbientSpan (declGroupSourceSpan (snd group)) (pushTcLevel (tcDeclGroup signatures group))) groups
    -- The predicates that each member abstracts over.
    --
    -- As in GHC, a partial signature without the extra-constraints wildcard
    -- does not let its binding abstract over a constraint. The members have
    -- the same predicates, thus one such signature applies to the group. If
    -- the monomorphism restriction applies to one member, it applies to the
    -- group.
    groupPredicates groupType wanteds members
      | [] <- partialSigs = generalizableResidualPreds groupType =<< solveInferredWanteds wanteds
      | otherwise = do
          restriction <- tcMonomorphismRestriction
          let restricted = restriction && any restrictedMember members
          predicates <-
            if restricted
              then restrictedResidualPreds groupType =<< solveWanteds wanteds
              else generalizableResidualPreds groupType =<< solveInferredWanteds wanteds
          case find (not . checkedSigExtraConstraints) partialSigs of
            Just sig -> [] <$ mapM_ (reportPartialSigPred sig) predicates
            Nothing -> pure predicates
      where
        partialSigs = mapMaybe fst members
        restrictedMember (maybeSig, matches) = all (null . matchPats) matches && not (maybe False checkedSigExtraConstraints maybeSig)
    componentFunction (groupId, group) =
      case group of
        MergedFunctionBind _ binder declarations matches ->
          Just (groupId, binder, matches, (`replaceFunctionDeclMatches` declarations))
        SingleDecl declaration ->
          case peelDeclSourceSpan declaration of
            DeclValue (PatternBind _ pattern' rhs)
              | Just binder <- patternBinderName pattern' ->
                  Just
                    ( groupId,
                      binder,
                      [zeroArgMatch (patternSpan pattern') rhs],
                      \case
                        [match] -> [replacePatternBindRhs (matchRhs match) declaration]
                        _ -> [declaration]
                    )
            _ -> Nothing

tcSingleDeclGroup :: Map Entity CheckedSig -> Int -> Decl -> TcM TcDeclGroupResult
tcSingleDeclGroup sigs groupId d =
  case peelDeclSourceSpan d of
    DeclValue (PatternBind _ pat rhs) ->
      case patternBinderName pat of
        Just binder -> do
          key <- resolvedUnqualifiedTermKey binder
          let displayName = renderBinderName binder
          (maybeMatches, bindings) <-
            case Map.lookup key sigs of
              Just sig ->
                tcTopLevelWithSig key displayName sig [zeroArgMatch (patternSpan pat <|> peelDeclSpan d) rhs]
              Nothing ->
                tcFunctionInfer key displayName [zeroArgMatch (patternSpan pat) rhs]
          let annotatedDecls = fmap (\case [match] -> [replacePatternBindRhs (matchRhs match) d]; _ -> [d]) maybeMatches
          pure (TcDeclGroupResult groupId bindings annotatedDecls)
        Nothing -> tcTopLevelPatternBind sigs groupId d pat rhs
    DeclPatSyn patSyn -> tcPatSynDecl sigs groupId d patSyn
    _ -> do
      bindings <- tcDecl d
      pure (TcDeclGroupResult groupId bindings Nothing)

-- | Type-check a top-level pattern binding that binds several variables,
-- such as @(low, high) = range x@.
--
-- Haskell 2010 rule 1 restricts a /simple/ pattern binding, which binds one
-- variable and is checked elsewhere. This binding may still be generalized
-- over the type variables that no constraint mentions, as GHC does, so
-- @panicPeeked, panicPopped :: void@ over a pair of calls to @error@ is
-- accepted. A residual class constraint is still an error: the restriction
-- leaves a pattern binding without quantified constraints.
--
-- The binders of the group are generalized together, over one shared set of
-- type variables, because they share the type of the right-hand side. The
-- desugarer builds one hidden value for that right-hand side and one
-- selector per binder, so each binder records the type variables its
-- selector abstracts and the type arguments that instantiate the shared
-- value. A type variable that the binder does not mention is instantiated
-- at the type that 'undeterminedTypeOfKind' gives: the unit type at kind
-- @Type@ and @Any@ at each other kind.
tcTopLevelPatternBind :: Map Entity CheckedSig -> Int -> Decl -> Pattern -> Rhs Expr -> TcM TcDeclGroupResult
tcTopLevelPatternBind sigs groupId d pat rhs = do
  let sp = patternSpan pat <|> peelDeclSpan d
      binders = patternBinderNames pat
  -- A binder with a signature is already in the environment. The others
  -- get a placeholder that the checked pattern fills in.
  placeholders <- forM binders $ \binder -> do
    key <- resolvedUnqualifiedTermKey binder
    case Map.lookup key sigs of
      Just sig -> do
        when (checkedSigPartial sig) (adoptSignatureMetas sig)
        ty <- unrestrictedSigType sig
        pure (binder, key, ty, Just sig)
      Nothing -> do
        ty <- freshMetaTv
        extendTermKeyEnvPermanent key (TcMonoIdBinder ty)
        pure (binder, key, ty, Nothing)
  ((rhs', rhsTy, pat'), failed) <-
    withErrorTracking $ do
      (rhs', rhsTy, rhsCts) <- inferRhsWithLocals inferExpr rhs
      (pat', bindings, patternCts) <- checkPatternBinding sp pat rhsTy
      tieCts <- forM bindings $ \(name, ty) ->
        case [placeholderTy | (binder, _, placeholderTy, _) <- placeholders, binder == name] of
          placeholderTy : _ -> pure <$> newWanted (LetOrigin sp) sp (EqPred placeholderTy ty)
          [] -> pure []
      solveResult <- solveWanteds (rhsCts <> patternCts <> simpleWanteds (concat tieCts))
      -- The monomorphism restriction leaves a pattern binding without
      -- quantified constraints. Its class constraints wait for the end of
      -- the module, where a use can fix their type variables.
      residualPreds <- restrictedResidualPreds rhsTy solveResult
      forM_ residualPreds $ \predicate ->
        emitError sp (UnsolvedWanted predicate (LetOrigin sp))
      pure (rhs', rhsTy, pat')
  if failed
    then pure (TcDeclGroupResult groupId [] Nothing)
    else do
      schemes <- generalizeGroupAndCommit QuantifyOwnVariables [] ((rhsTy, []) : [(ty, []) | (_, _, ty, _) <- placeholders])
      case schemes of
        [] -> abortTc "pattern binding lost its generalized right-hand side"
        -- A pattern binding that binds no name, such as @_ = e@, is only
        -- type-checked, as GHC does. No program can use its value, so the
        -- module does not keep the declaration.
        _
          | null placeholders -> pure (TcDeclGroupResult groupId [] (Just []))
        rhsScheme@(ForAll rhsTyVars _ _) : binderSchemes -> do
          results <- forM (zip placeholders binderSchemes) $ \((binder, key, ty, maybeSig), scheme) -> do
            let name = unqualifiedNameText binder
            case maybeSig of
              Nothing -> finalizeInferredTermEnvPermanent key ty scheme
              -- The wildcards of a signature without type variables only
              -- give the shape of the inferred type.
              Just sig
                | checkedSigPartial sig,
                  null (typeSchemeTyVars (checkedSigScheme sig)) ->
                    replaceTermKeyEnvPermanent key (TcIdBinder scheme Closed)
              Just sig ->
                unless (equivalentTypeSchemes scheme (checkedSigScheme sig)) $
                  emitError (checkedSigSpan sig) $
                    OtherError
                      ( "the signature of "
                          <> T.unpack name
                          <> " does not match the type its pattern binding gives it: "
                          <> renderTcType (schemeToType scheme)
                      )
            typeArgs <- mapM (patternBindTypeArgument scheme) rhsTyVars
            zonkedTy <- zonkType (schemeToType scheme)
            let pending = TcAnnotation (typeSchemeBody scheme) (typeSchemeTyVars scheme) typeArgs [] [] [] 0
            pure ((name, pending), TcBindingResult key (renderBinderName binder) zonkedTy)
          zonkedRhsTy <- zonkType (schemeToType rhsScheme)
          rhsKey <- patternRhsTermKey pat
          let decl' = replacePatternBind (reannotatePatternBinders (map fst results) pat') rhs' d
              patternResult = TcBindingResult rhsKey "<pattern>" zonkedRhsTy
          pure (TcDeclGroupResult groupId (patternResult : map snd results) (Just [decl']))
  where
    -- The temporary monomorphic entries of this group must not stop it from
    -- generalizing over its own meta-variables.
    -- The monomorphism restriction still forbids a quantified constraint, so
    -- a signature with a context cannot describe a pattern binding.
    unrestrictedSigType sig =
      case checkedSigScheme sig of
        ForAll _ (_ : _) body -> do
          emitError (checkedSigSpan sig) (OtherError ("the signature of a pattern binding must not have a context: " <> T.unpack (checkedSigName sig)))
          pure body
        scheme -> fst <$> instantiate scheme

    -- The type argument that instantiates one type variable of the shared
    -- right-hand side for one selector.
    patternBindTypeArgument scheme tyVar
      | tyVar `elem` typeSchemeTyVars scheme = pure (TcTyVar tyVar)
      | otherwise = undeterminedTypeOfKind =<< zonkType (tvKind tyVar)

typeSchemeTyVars :: TypeScheme -> [TyVarId]
typeSchemeTyVars (ForAll tyVars _ _) = tyVars

-- | The key of the right-hand side of a pattern binding that binds no
-- single name. The right-hand side is not a binder of its own, so it
-- borrows the module of the binders it feeds.
patternRhsTermKey :: Pattern -> TcM Entity
patternRhsTermKey pat = do
  keys <- mapM resolvedUnqualifiedTermKey (patternBinderNames pat)
  case [(package, moduleName') | GlobalTerm package moduleName' _ <- keys] of
    (package, moduleName') : _ -> pure (GlobalTerm package moduleName' resultName)
    [] -> abortTc ("pattern binding " <> T.unpack resultName <> " binds no top-level name")
  where
    resultName = patternBindingResultName pat

replacePatternBind :: Pattern -> Rhs Expr -> Decl -> Decl
replacePatternBind pat rhs decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replacePatternBind pat rhs inner)
    DeclTc ann inner -> DeclTc ann (replacePatternBind pat rhs inner)
    DeclError ann inner -> DeclError ann (replacePatternBind pat rhs inner)
    DeclValue (PatternBind mult _ _) -> DeclValue (PatternBind mult pat rhs)
    _ -> decl

-- | A field selector of a record pattern synonym lives in the module of
-- the synonym.
patSynFieldTermKey :: Entity -> Text -> TcM Entity
patSynFieldTermKey key field =
  case key of
    EntityGlobal global -> pure (GlobalTerm (globalNamePackage global) (globalNameModule global) field)
    _ -> abortTc ("record pattern synonym field " <> T.unpack field <> " is not a top-level binder")

tcMergedFunctionGroup :: Map Entity CheckedSig -> Int -> UnqualifiedName -> [Decl] -> [Match] -> TcM TcDeclGroupResult
tcMergedFunctionGroup sigs groupId binder decls matches = do
  let displayName = renderBinderName binder
  key <- resolvedUnqualifiedTermKey binder
  (maybeMatches, bindings) <- case Map.lookup key sigs of
    Just sig ->
      -- Use the declared type signature for checking.
      tcTopLevelWithSig key displayName sig matches
    Nothing -> do
      -- No signature: infer the type.
      tcFunctionInfer key displayName matches
  let annotatedDecls = fmap (`replaceFunctionDeclMatches` decls) maybeMatches
  pure (TcDeclGroupResult groupId bindings annotatedDecls)

-- | Check a top-level binding against its signature. A partial signature
-- is then closed over what its wildcards left open.
tcTopLevelWithSig :: Entity -> Text -> CheckedSig -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcTopLevelWithSig key displayName sig matches
  | checkedSigExtraConstraints sig = tcFunctionInferWith (Just sig) key displayName matches
  | otherwise = do
      when (checkedSigPartial sig) (adoptSignatureMetas sig)
      (maybeMatches, bindings) <- tcFunctionWithSig key displayName sig matches
      bindings' <-
        if checkedSigPartial sig
          then mapM (generalizePartialSigBinding key) bindings
          else pure bindings
      pure (maybeMatches, bindings')

-- | Give the wildcards of a partial signature, and their kinds, the level
-- of the binding group that checks its binder. See 'adoptMetaLevels'.
adoptSignatureMetas :: CheckedSig -> TcM ()
adoptSignatureMetas sig = do
  ty <- zonkType (schemeToType (checkedSigScheme sig))
  adoptMetaLevels =<< reachableMetaVars (collectMetaVars ty)

-- | Close a binding with a partial signature over the wildcards its body
-- left open, as GHC infers the rest of a partial signature. The binder
-- registered from the signature still mentions the wildcard
-- meta-variables, so it is replaced by the generalized scheme.
generalizePartialSigBinding :: Entity -> TcBindingResult -> TcM TcBindingResult
generalizePartialSigBinding key (TcBindingResult resultKey displayName ty) = do
  let ForAll sigTyVars sigPreds body = typeSchemeFromType ty
  generalized <- generalizeAndCommit body sigPreds
  let ForAll extraTyVars preds body' = generalized
  -- The signature's binders were written; the generalized extras were not.
  let scheme = Scheme extraTyVars sigTyVars preds body'
      binder = TcIdBinder scheme Closed
  replaceTermKeyEnvPermanent key binder
  zonkedTy <- zonkType (schemeToType scheme)
  pure (TcBindingResult resultKey displayName zonkedTy)

-- | Bring the names of the patterns for types of one equation into scope.
-- Each name is the type variable of its binder (see 'dropTypePatterns').
withTypePatternAliases :: [TyVarId] -> [(Text, Text)] -> TcM a -> TcM a
withTypePatternAliases binders aliases
  | null aliases = id
  | otherwise =
      withImpliedScopedTyVars
        (Map.fromList [(alias, (tyVar, tvKind tyVar)) | (alias, name) <- aliases, Just tyVar <- [find ((== name) . tvName) binders]])

-- | Type-check a function without a type signature (infer).
tcFunctionInfer :: Entity -> Text -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcFunctionInfer = tcFunctionInferWith Nothing

-- | Infer a function. A signature with the extra-constraints wildcard, as
-- in @value :: _ => a@, gives the shape of the type, as in GHC. The
-- shape is the signature with a fresh meta-variable for each of its type
-- variables, and its predicates are wanted. The binding then abstracts
-- over the constraints that its body needs. The monomorphism restriction
-- does not apply to it, as in GHC.
tcFunctionInferWith :: Maybe CheckedSig -> Entity -> Text -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcFunctionInferWith shape key displayName matches = do
  restriction <- tcMonomorphismRestriction
  -- Haskell 2010 rule 1: a binding without arguments and without a
  -- signature does not abstract over its constraints.
  let restricted = restriction && isNothing shape && all (null . matchPats) matches
  mapM_ adoptSignatureMetas shape
  (placeholderTy, shapePreds) <- maybe ((,[]) <$> freshMetaTv) (instantiate . checkedSigScheme) shape
  ((matches', ty, residualPreds), failed) <-
    withErrorTracking $ do
      -- The signature registered a binder before the group check. The
      -- placeholder replaces it.
      (if isJust shape then replaceTermKeyEnvPermanent else extendTermKeyEnvPermanent) key (TcMonoIdBinder placeholderTy)
      (matches', ty, cts') <- tcMatches matches
      -- A recursive use sees the placeholder. The placeholder and the
      -- inferred type must be one type, else the use has a free result type.
      tie <- newWanted (LetOrigin Nothing) Nothing (EqPred placeholderTy ty)
      shapeCts <- mapM (newWanted (LetOrigin Nothing) Nothing) shapePreds
      solveResult <- (if restricted then solveWanteds else solveInferredWanteds) (simpleWanteds (tie : shapeCts) <> cts')
      residualPreds <- (if restricted then restrictedResidualContexts True else generalizableResidualContexts) ty solveResult
      pure (matches', ty, residualPreds)
  if failed
    then pure (Nothing, [])
    else do
      -- A predicate of a nested context is deeper in the type of the
      -- binding by the number of the parameters of the binding (see
      -- 'schemePredDepths').
      let arity = maybe 0 (length . matchPats) (listToMaybe matches)
          depths = [if depth > 0 then arity + depth else 0 | (_, depth) <- residualPreds]
      scheme <- withPredDepths depths <$> generalizeAndCommit ty (map fst residualPreds)
      let schemeTy = schemeToType scheme
      zonkedTy <- zonkType schemeTy
      finalizeInferredTermEnvPermanent key placeholderTy scheme
      matches'' <- annotateRecursiveTermOccurrences (Map.singleton key scheme) matches'
      pure (Just matches'', [TcBindingResult key displayName zonkedTy])

-- | Solve the constraints of the restricted top-level bindings after all
-- bindings of the module are checked. The uses of the bindings fixed
-- their type variables where they could. Defaulting then fixes each
-- ambiguous type variable that is still open, as in GHC.
solveTopLevelDeferredCts :: TcM ()
solveTopLevelDeferredCts = do
  deferred <- takeTopLevelDeferredCts
  unless (null deferred) $ do
    solved <- solveWithImpls deferred []
    let stuck = srResidual solved <> inertDicts (srInerts solved)
    defaulted <- defaultAmbiguousMetas [] stuck
    remaining <-
      if defaulted
        then do
          again <- solveWithImpls stuck []
          pure (srResidual again <> inertDicts (srInerts again))
        else pure stuck
    forM_ (nubBy sameCtPred remaining) reportUnsolvedDict

-- | Write the solved meta-variables into the type of a top-level binder.
zonkGlobalTermBinder :: Entity -> TcM ()
zonkGlobalTermBinder key = do
  binder <- lookupTermKey key
  case binder of
    Just (TcIdBinder scheme@(Scheme inferred specified predicates body) closedness) -> do
      predicates' <- mapM zonkPredWithDefaultKinds predicates
      body' <- zonkType body
      replaceTermKeyEnvPermanent key (TcIdBinder (keepPredDepths scheme (Scheme inferred specified predicates' body')) closedness)
    _ -> pure ()

-- | Type-check a declaration, returning binding results for value bindings.
tcDecl :: Decl -> TcM [TcBindingResult]
tcDecl (DeclValue vd) = tcValueDecl vd
tcDecl (DeclSourceSpan _ inner) = tcDecl inner
tcDecl (DeclTc _ inner) = tcDecl inner
tcDecl (DeclError _ inner) = tcDecl inner
tcDecl _ = pure []

-- | Type-check a value declaration.
tcValueDecl :: ValueDecl -> TcM [TcBindingResult]
tcValueDecl (FunctionBind binder matches) = do
  let displayName = renderBinderName binder
  key <- resolvedUnqualifiedTermKey binder
  snd <$> tcFunctionInfer key displayName matches
tcValueDecl (PatternBind _ pat rhs) = case patternBindingName pat of
  -- Bare variable pattern (e.g. @x = 5@, @(.>.) = (++)@): type-check as a
  -- zero-argument function so that the binding gets generalized and registered
  -- in the environment.
  Just (_, displayName) -> do
    case patternBinderName pat of
      Just binder -> do
        key <- resolvedUnqualifiedTermKey binder
        snd <$> tcFunctionInfer key displayName [zeroArgMatch (patternSpan pat) rhs]
      Nothing -> abortTc "a named pattern binding does not have binder syntax"
  -- Non-trivial pattern binding: infer the RHS type without generalization.
  Nothing -> do
    key <- patternRhsTermKey pat
    (_rhs', ty) <- tcRhs rhs
    zonkedTy <- zonkType ty
    pure [TcBindingResult key "<pattern>" zonkedTy]

zeroArgMatch :: Maybe SourceSpan -> Rhs Expr -> Match
zeroArgMatch sp rhs =
  Match
    { matchSourceSpan = sourceSpanAnn sp,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = [],
      matchRhs = rhs
    }

sourceSpanAnn :: Maybe SourceSpan -> SourceSpan
sourceSpanAnn = fromMaybe noSourceSpan

-- | Type-check a list of matches (equations for a function binding).
--
-- All equations must have the same number of patterns and produce
-- a consistent function type. We infer the type from each equation
-- and unify them.
tcMatches :: [Match] -> TcM ([Match], TcType, WantedConstraints)
tcMatches [] = do
  ty <- freshMetaTv
  pure ([], ty, mempty)
tcMatches matches@(m0 : _) = do
  let nArgs = length (matchPats m0)
  if nArgs == 0
    then do
      -- No patterns: just infer the RHS of the first match.
      (rhs0, ty0, cts0) <- inferRhsExpr (matchRhs m0)
      restResults <- mapM (unifyMatchRhs ty0) (drop 1 matches)
      let firstMatch = m0 {matchRhs = rhs0}
          restMatches = map fst restResults
          restCts = foldMap snd restResults
      pure (firstMatch : restMatches, ty0, cts0 <> restCts)
    else do
      -- Create fresh meta-variables for the argument types and result type.
      argTys <- mapM (const freshMetaTv) [1 .. nArgs]
      resTy <- freshMetaTv
      -- Process each equation.
      results <- mapM (tcMatchEquation Nothing argTys resTy) matches
      let funTy = foldr TcFunTy resTy argTys
      pure (map fst results, funTy, foldMap snd results)

-- | Unify an additional match equation's RHS with the expected type.
unifyMatchRhs :: TcType -> Match -> TcM (Match, WantedConstraints)
unifyMatchRhs expectedTy match = do
  (rhs', rhsTy, rhsCts) <- inferRhsExpr (matchRhs match)
  ev <- freshEvVar
  let sp = knownSourceSpan (matchSourceSpan match)
      rhsSp = rhsExprSpan (matchRhs match) <|> sp
      eqCt =
        mkWantedEqCt
          TypeTrace
            { typeTraceType = rhsTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ExpressionTypeOrigin rhsSp
            }
          TypeTrace
            { typeTraceType = expectedTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = ConstraintTypeOrigin (AppOrigin sp)
            }
          ev
          (AppOrigin rhsSp)
          rhsSp
  pure (match {matchRhs = rhs'}, rhsCts <> simpleWanted eqCt)

-- | Infer the type of a right-hand side expression.
inferRhsExpr :: Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
inferRhsExpr = inferRhsWithLocals inferExpr

-- | Type-check a right-hand side (solving constraints immediately).
tcRhs :: Rhs Expr -> TcM (Rhs Expr, TcType)
tcRhs rhs = do
  (rhs', ty, cts) <- inferRhsWithLocals inferExpr rhs
  _ <- solveWanteds cts
  pure (rhs', ty)
