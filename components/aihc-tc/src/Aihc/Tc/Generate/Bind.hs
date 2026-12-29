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
    localSigToScheme,
    sigToScheme,
    annotateRecursiveTermOccurrences,
    prepareScrutinee,
  )
where

import Aihc.Resolve (Identifier (..), ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotated (..), TcAnnotation (..), pendingAnnotation)
import Aihc.Tc.Constraint
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..))
import Aihc.Tc.Generalize (GroupQuantification (..), collectMetaVars, escapedSkolems, generalizeGroupAndCommit, predMetaVars, quantifiableEquality, substMetasPred)
import {-# SOURCE #-} Aihc.Tc.Generate.Expr (checkRhs)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Generate.PatternBranch (patternSkolemSubstitution, solvePatternBranch)
import Aihc.Tc.Instantiate (Instantiation (..), instantiate, instantiateWithArgs)
import Aihc.Tc.Kind (deferKindMetas, explicitForallNames, hasExtraConstraintsWildcard, hasWildcardType, scopedSigTyVars, sigToScheme, zonkKind)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeMetasOfKinds)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), floatableWanteds, implicationResiduals, partitionTrappedCts, removeImplicationWanteds, solveConstraints, solveTree)
import Aihc.Tc.Solve.Congruence (allGivenEqualities)
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), reduceByInstance, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality, splitStuckEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, typeMentionsFamily)
import Aihc.Tc.Solve.FunDep (improveFunDeps, improveFunDepsEarly, superClassEqualities)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax
  ( noSourceSpan, SourceSpan,
    ArithSeq (..),
    CaseAlt (..),
    CompStmt (..),
    Decl (..),
    DoStmt (..),
    Expr (..),
    GuardQualifier (..),
    GuardedRhs (..),
    LambdaCaseAlt (..),
    Match (..),
    MultiplicityTag,
    Name (..),
    PatSynDecl (..),
    PatSynDir (..),
    Pattern (..),
    PatternTc (..),
    RecordField (..),
    ResolutionResult (..),
    Rhs (..),
    SourceSpan,
    ForallTelescope (..),
    TyVarBinder (..),
    Type (..),
    UnqualifiedName (..),
    ValueDecl (..),
    addNameTc,
    annotateFunCast,
    annotateRhsCast,
    knownSourceSpan,
    arithSeqMethod,
    doBindMethodsNames,
    doRecMethodsNames,
    listMatchNames,
    literalMatchNames,
    literalSyntaxNames,
    nPlusKMatchNames,
    nameResolved,
    peelDeclSourceSpan,
    peelDoStmtSourceSpan,
    unqualifiedNameText,
  )
import Aihc.Tc.Syntax.Traverse (Collect, Walk (..), Walkable, collected, idWalk, runCollect, walk)
import Aihc.Tc.TypeScheme (schemeToType, typeSchemeFromType)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (defaultPartialSchemeKinds, defaultTypeSchemeKinds, zonkImplicitParamPred, zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, forM_, unless, void, when, (<=<))
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight, partitionEithers)
import Data.Graph qualified as Graph
import Data.List (mapAccumL, partition)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe, maybeToList)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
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

-- | The binders of a local group that have a type signature, with the
-- scheme that signature gives them.
localSchemeBinders :: [Decl] -> TcM [(UnqualifiedName, TcBinder)]
localSchemeBinders decls = do
  binderKeys <- Set.fromList . concat <$> mapM declaredBinderKeys decls
  concat <$> mapM (extract binderKeys) decls
  where
    extract binderKeys decl =
      case peelDeclSourceSpan decl of
        DeclTypeSig names ty
          | not (hasWildcardType ty) -> do
              scheme <- localSigToScheme ty
              keyed <- mapM (\name -> (,name) <$> resolvedUnqualifiedTermKey name) names
              pure [(name, localSchemeBinder scheme) | (key, name) <- keyed, Set.member key binderKeys]
        _ -> pure []

-- | The binder of a local binding with a scheme, from a signature or from
-- generalization. As in GHC, the binder is closed only when its type has no
-- free type variable. In @f :: forall a. ... where t :: T a@, the type of
-- @t@ has the type variable @a@ of @f@. Thus a binding that uses @t@ is not
-- closed, and MonoLocalBinds does not generalize it.
localSchemeBinder :: TypeScheme -> TcBinder
localSchemeBinder scheme@(ForAll tyVars predicates body)
  | Set.null (Set.difference free bound) = TcIdBinder scheme Closed
  | otherwise = TcIdBinder scheme NotClosed
  where
    bound = Set.fromList (map tvUnique tyVars)
    free = Set.unions (typeFreeTyVars body : map predFreeTyVars predicates)

-- | Convert a local signature to a type scheme. The signature is complete
-- after its check, thus the kind meta-variables that it leaves open are
-- settled now. In @let x :: M f a@ with @M (f :: k -> Type) (a :: k)@,
-- the kind @k@ stays open. Without PolyKinds it defaults to 'Type', as in
-- GHC. With PolyKinds the signature quantifies the kind, as in GHC: @go ::
-- forall xs. Shape xs -> Int@ is @forall {k} (xs :: [k]). Shape xs -> Int@.
-- Each use of the binding can then use a different kind. A kind meta that
-- the environment can reach does not belong to the signature. It is
-- settled after the component, as the kinds of a generalized local
-- binding are.
localSigToScheme :: Type -> TcM TypeScheme
localSigToScheme ty = do
  scheme <- sigToScheme ty
  polyKinds <- getPolyKinds
  if polyKinds
    then generalizeLocalSigKinds scheme
    else (if hasWildcardType ty then defaultPartialSchemeKinds else defaultTypeSchemeKinds) scheme

generalizeLocalSigKinds :: TypeScheme -> TcM TypeScheme
generalizeLocalSigKinds scheme@(Scheme inferred specified predicates body) = do
  scoped <- getScopedTyVars
  scopedKinds <- mapM (zonkKind . snd) (Map.elems scoped)
  environment <- reachableKindMetas (concatMap collectMetaVars scopedKinds)
  ownKinds <- mapM (zonkKind . tvKind) (inferred <> specified)
  -- A kind meta of an enclosing scope stays open. See 'TcLevel'.
  outer <- filterM isOuterMeta =<< reachableKindMetas (concatMap collectMetaVars ownKinds)
  -- A top-level signature uses the same rule. Thus @f :: k -> Type@ in
  -- the kind @P f a@ becomes a variable together with @k@.
  kindVariables <- generalizeMetasOfKinds (environment <> outer) AllKindMetas ownKinds
  inferred' <- mapM deferTyVarKind inferred
  specified' <- mapM deferTyVarKind specified
  predicates' <- mapM zonkPred predicates
  body' <- zonkType body
  pure (keepPredDepths scheme (Scheme (kindVariables <> inferred') specified' predicates' body'))
  where
    deferTyVarKind tyVar = do
      kind <- deferKindMetas deferKindMeta (tvKind tyVar)
      pure (setTyVarKind kind tyVar)

-- | The given kind meta-variables and each meta-variable that their kinds
-- mention, transitively.
reachableKindMetas :: [Unique] -> TcM [Unique]
reachableKindMetas = go []
  where
    go seen [] = pure (reverse seen)
    go seen (unique : rest)
      | unique `elem` seen = go seen rest
      | otherwise = do
          kind <- readMetaTvKind unique >>= zonkKind
          go (unique : seen) (collectMetaVars kind ++ rest)

-- | Split the declarations of a local group into its strongly connected
-- components, in dependency order. A binding is generalized before the
-- bindings that use it, so a use gets a fresh instance. The equations of
-- one binder stay together. A signature joins the component of each binder
-- it names, so the result lists it more than once.
--
-- A reference to a binder with a type signature is not an edge: that binder
-- has its type already, so the binding that uses it does not have to be
-- inferred together with it. This is what makes a group like
-- @go d = .. apply ..; apply :: .. ; apply f = .. go ..@ work, where @go@
-- must be generalized for @apply@ to have its signature type.
localDeclComponents :: [Decl] -> TcM [([Int], [Decl])]
localDeclComponents decls = do
  let indexed = zip [0 :: Int ..] decls
  infos <- mapM (\(index, decl) -> (index,decl,,) <$> declaredBinderKeys decl <*> declTermReferences decl) indexed
  let owners = Map.fromListWith min [(key, index) | (index, _, keys, _) <- infos, key <- keys]
      nodeOf (index, _, keys, _) = maybe index (\key -> Map.findWithDefault index key owners) (listToMaybe keys)
      valueNodes = MonoidMap.fromList [(nodeOf info, Set.singleton index) | info@(index, _, keys, _) <- infos, not (null keys)]
      nodeDeps = MonoidMap.fromList [(nodeOf info, Set.fromList (mapMaybe (`Map.lookup` owners) (Set.toList deps))) | info@(_, _, keys, deps) <- infos, not (null keys)]
  signatureNodes <- concat <$> mapM signatureOwners infos
  let attached = MonoidMap.fromList [(node, Set.singleton index) | (index, key, _) <- signatureNodes, Just node <- [Map.lookup key owners]]
      -- A partial signature does not give a complete type, so its binder
      -- stays in the component of the bindings it depends on. A pattern
      -- binding has a node for all of its binders. Thus, the node is signed
      -- only when each binder has a complete signature. In @int :: Integer;
      -- (int, frac) = properFraction n@, a use of @frac@ is an edge.
      signedKeys = Set.fromList [key | (_, key, True) <- signatureNodes]
      nodeKeys = Map.fromListWith (<>) [(node, [key]) | (key, node) <- Map.toList owners]
      signedNodes = Map.keysSet (Map.filter (all (`Set.member` signedKeys)) nodeKeys)
      graph = [(node, node, Set.toList (MonoidMap.get node nodeDeps `Set.difference` signedNodes)) | node <- Set.toList (MonoidMap.nonNullKeys valueNodes)]
      componentIndices component =
        let nodes = Graph.flattenSCC component
            indices = Set.toList (Set.unions [MonoidMap.get node nodeIndices | node <- nodes])
         in (indices, map (decls !!) indices)
      nodeIndices = valueNodes <> attached
      attachedIndices = Set.unions attached
      -- A declaration without binders that no component holds, such as a
      -- signature for a binder outside the group, goes last.
      loose = [index | (index, _, keys, _) <- infos, null keys, not (Set.member index attachedIndices)]
      components = map componentIndices (Graph.stronglyConnComp graph)
  pure (if null loose then components else components <> [(loose, map (decls !!) loose)])
  where
    signatureOwners (index, decl, _, _) =
      case peelDeclSourceSpan decl of
        DeclTypeSig names ty -> do
          keys <- mapM resolvedUnqualifiedTermKey names
          pure [(index, key, not (hasWildcardType ty)) | key <- keys]
        _ -> pure []

-- | Annotate each occurrence of a generalized binder inside its own group
-- with the type arguments and the given evidence of its scheme. Inside the
-- group the binder was a monomorphic placeholder, so the occurrence has no
-- instantiation. The desugarer then applies the quantified variables and
-- the dictionary parameters, like a top-level recursive function does.
annotateRecursiveOccurrences :: [(UnqualifiedName, TcBinder)] -> [Decl] -> TcM [Decl]
annotateRecursiveOccurrences binders decls = do
  schemes <- Map.fromList . catMaybes <$> mapM schemeEntry binders
  annotateRecursiveTermOccurrences schemes decls
  where
    schemeEntry (name, binder) =
      case binder of
        TcIdBinder scheme@(ForAll tyVars predicates _) _
          | not (null tyVars) || not (null predicates) -> do
              key <- resolvedLocalTermKey name
              pure (Just (key, scheme))
        _ -> pure Nothing

-- | Add type arguments and evidence to recursive uses of generalized terms.
annotateRecursiveTermOccurrences :: (Walkable syntax) => Map Entity TypeScheme -> [syntax] -> TcM [syntax]
annotateRecursiveTermOccurrences recursiveSchemes decls
  | Map.null recursiveSchemes = pure decls
  | otherwise = mapM (walk idWalk {walkPlainNames = False, walkExpr = \children expr -> children expr >>= annotateExpr recursiveSchemes}) decls
  where
    -- An infix application and an operator section name the binder in an
    -- operator field and not in an 'EVar' node. The annotation of such an
    -- occurrence goes on the name, which is where the desugarer reads the
    -- instantiation of an operator.
    annotateExpr schemes expr =
      case expr of
        EVar name -> do
          pending <- occurrencePending schemes name
          case pending of
            Nothing -> pure expr
            Just annotation ->
              pure $ case knownSourceSpan (nameSourceSpan name) of
                Just sp -> ESourceSpan sp (EVar (addNameTc (fromTcAnnotation annotation) name))
                Nothing -> EVar (addNameTc (fromTcAnnotation annotation) name)
        EInfix left operator right -> (\operator' -> EInfix left operator' right) <$> annotateOperator schemes operator
        ESectionL tc left operator -> ESectionL tc left <$> annotateOperator schemes operator
        ESectionR tc operator right -> (\operator' -> ESectionR tc operator' right) <$> annotateOperator schemes operator
        _ -> pure expr

    annotateOperator schemes name = do
      pending <- occurrencePending schemes name
      pure $ case pending of
        Nothing -> name
        Just annotation -> addNameTc (fromTcAnnotation annotation) name

    occurrencePending schemes name =
      case nameResolved name of
        Just resolution
          | resolutionNamespace resolution == ResolutionNamespaceTerm -> do
              key <- resolvedTermKey name
              case Map.lookup key schemes of
                Just (ForAll tyVars predicates body) -> do
                  evidenceVars <- mapM givenEvidence predicates
                  pure (Just (pendingAnnotation body (map TcTyVar tyVars) evidenceVars []))
                Nothing -> pure Nothing
        _ -> pure Nothing

    givenEvidence predicate = do
      evidence <- freshEvVar
      bindEvidence evidence (EvGiven predicate)
      pure evidence

-- | Every term that a declaration refers to, by resolved key. The walk
-- covers every syntax form, and it does not remove the binders of the
-- declaration, so the result is a superset of the free variables. The
-- dependency analysis only looks up the binders of the group in it.
declTermReferences :: Decl -> TcM (Set.Set Entity)
declTermReferences decl = do
  named <- mapM resolvedTermKey [name | name <- runCollect (walk collectNames) decl, hasTermResolution name]
  -- A record update names field labels and no head, so nothing above
  -- resolves the pattern synonym it rebuilds. Look its owner up by label.
  updated <- declaredRecordPatSynOwners (runCollect (walk collectUpdatedLabels) decl)
  pure (Set.fromList (named <> updated))
  where
    collectNames :: Walk (Collect Name)
    collectNames = idWalk {walkPlainNames = False, walkName = \children name -> collected [name] *> children name}
    collectUpdatedLabels :: Walk (Collect Text)
    collectUpdatedLabels = idWalk {walkPlainNames = False, walkExpr = \children expr -> collected (updatedLabels expr) *> children expr}
    updatedLabels expr =
      case expr of
        ERecordUpd _ fields -> map (nameText . recordFieldName) fields
        _ -> []
    -- The name of built-in list or tuple syntax is not a term.
    hasTermResolution name =
      case nameResolved name of
        Just resolution -> resolutionNamespace resolution == ResolutionNamespaceTerm && resolutionTarget resolution /= EntitySyntax
        Nothing -> False

-- | The binders that a declaration defines.
declaredBinderKeys :: Decl -> TcM [Entity]
declaredBinderKeys decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name _) -> (: []) <$> resolvedUnqualifiedTermKey name
    DeclValue (PatternBind _ pat _) -> Set.toList <$> patternBinderKeys pat
    DeclPatSyn patSyn -> (: []) <$> resolvedUnqualifiedTermKey (patSynDeclName patSyn)
    _ -> pure []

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
  shapeCts <- forM (concatMap snd (Map.elems shapes)) $ \predicate -> do
    evidence <- freshEvVar
    pure (mkWantedCt predicate evidence (LetOrigin Nothing) Nothing)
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

-- | The equalities without givens of a local group that the group can solve,
-- and the other constraints.
--
-- An equality that mentions a meta variable of an enclosing monomorphic
-- local binder waits. The group can be in a GADT branch, and such a branch
-- does not fix that meta variable (see 'solvePatternBranch'). In @let u o =
-- failWith (k o) in case p of PStr -> let a = ... Nothing -> u [] ... in a; _
-- -> u []@, the group of @a@ would otherwise fix the result type of @u@ to
-- @String@ under the given @r ~ String@. The last branch fixes it to @r@.
partitionGroupEqualities :: [Ct] -> TcM ([Ct], [Ct])
partitionGroupEqualities cts = do
  outerTypes <- monoLocalBinderTypes >>= mapM zonkType
  let outerMetas = Set.fromList (concatMap collectMetaVars outerTypes)
      plainEquality ct predicate = case predicate of
        EqPred {} -> null (ctBranchGivens ct) && not (any (`Set.member` outerMetas) (predMetaVars predicate))
        _ -> False
  tagged <- forM cts $ \ct -> do
    predicate <- zonkPred (ctPred ct)
    pure (if plainEquality ct predicate then Left ct else Right ct)
  pure (partitionEithers tagged)

-- | Solve the equalities without givens of a local group, then solve each
-- branch equality. As in GHC, a branch does not fix a meta variable of the
-- enclosing scope. These are the meta variables of the result type of the
-- branch (see 'ctBranchOuterMetas'), and the meta variables that the
-- environment and the binders of the group mention. Thus the solve of a
-- branch equality must keep each such meta variable a distinct meta
-- variable. It can fix a meta variable of the branch only, as the type of
-- a method in the branch. In @showText x = case ... of Just Refl -> x@,
-- the solve would fix the type of @x@, which the binder mentions. If a
-- solve fails, or fixes an outer meta variable, go back to the state
-- before the solve, and give 'False'.
--
-- The other constraints that left a branch with its givens must then have
-- a solution too. The group does not abstract over them. A given such as
-- @b ~ Int@, with the meta variable @b@, does not yet rewrite a wanted
-- @Num b@ to @Num Int@. Thus the group with such a wanted stays
-- monomorphic, as before. The solve of these constraints has the same
-- check of the outer meta variables. A functional dependency or a
-- constraint family with a given of the branch can also fix one.
proveBranchEqualities :: [TcType] -> [Ct] -> [Ct] -> TcM Bool
proveBranchEqualities groupTypes otherCts branchEqualities = do
  before <- saveTcSnapshot
  _ <- solveConstraints [ct | ct <- otherCts, isPlainEquality ct]
  equalitiesProved <- allM (solveKeepingOuterMetas . pure) branchEqualities
  proved <-
    if equalitiesProved
      then solveKeepingOuterMetas [ct | ct <- otherCts, not (null (ctBranchGivens ct))]
      else pure False
  unless proved (restoreTcSnapshot before)
  pure proved
  where
    isPlainEquality ct = case ctPred ct of
      EqPred {} -> null (ctBranchGivens ct)
      _ -> False
    -- Solve the constraints completely, and keep each outer meta variable
    -- a distinct meta variable. The outer meta variables are the meta
    -- variables of the types of the group, and the meta variables of the
    -- constraints that have a lower level than the group.
    --
    -- The solver can solve an equality with an outer meta variable by a
    -- unification, and not with the givens. GHC uses the given. In @cheat
    -- p = case p of PAssign _ _ -> empty; _ -> dflt p@ with @PAssign ::
    -- ... -> Prompt (Map R Nat)@, the branch equality is @Map k v ~ a@
    -- with the given @a ~ Map R Nat@. The solver would fix @a := Map k
    -- v@. Thus, if the first solve fixes an outer meta variable, solve
    -- again. Each given that fixes an outer meta variable first rewrites
    -- the equality, here to @Map k v ~ Map R Nat@. That solve fixes only
    -- the meta variables of the branch. The given then proves the
    -- equality as written.
    solveKeepingOuterMetas cts = do
      branchGivens <- mapM (zonkPred . ctPred) (concatMap ctBranchGivens cts)
      if any isUnknownConstraint branchGivens
        then pure False
        else do
          predicates <- mapM (zonkPred . ctPred) cts
          enclosing <- filterM isOuterMeta (nubOrd (concatMap predMetaVars predicates))
          groupMetas <- concatMap collectMetaVars <$> mapM zonkType groupTypes
          outerMetas <- nubOrd . concatMap collectMetaVars <$> mapM (zonkType . TcMetaTv) (concatMap ctBranchOuterMetas cts <> enclosing <> groupMetas)
          let keepsOuterMetas = do
                solutions <- mapM (zonkType . TcMetaTv) outerMetas
                let bareMetas = [unique | TcMetaTv unique <- solutions]
                pure (length bareMetas == length outerMetas && length (nubOrd bareMetas) == length bareMetas)
              solved result = null (srResidual result) && null (inertDicts (srInerts result))
          attempt <- saveTcSnapshot
          result <- solveConstraints cts
          kept <- keepsOuterMetas
          if solved result && kept
            then pure True
            else do
              restoreTcSnapshot attempt
              rewritten <- concat <$> mapM (rewrittenByGivens (Set.fromList outerMetas)) cts
              if null rewritten
                then pure False
                else do
                  rewrittenResult <- solveConstraints rewritten
                  result' <- solveConstraints cts
                  kept' <- keepsOuterMetas
                  pure (solved rewrittenResult && solved result' && kept')
    -- An equality with each outer meta variable that a given of its
    -- branch fixes replaced by the type of that given. The new wanted has
    -- no givens and fresh evidence: it only fixes meta variables.
    rewrittenByGivens outerMetas ct = case ctPred ct of
      EqPred {} -> do
        givens <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
        let substitution =
              [ (unique, ty)
              | EqPred left right <- givens,
                (TcMetaTv unique, ty) <- [(left, right), (right, left)],
                Set.member unique outerMetas,
                unique `notElem` collectMetaVars ty
              ]
        if null substitution
          then pure []
          else do
            predicate <- zonkPred (ctPred ct)
            evidence <- freshEvVar
            pure [mkWantedCt (substMetasPred substitution predicate) evidence (ctOrigin ct) (ctLoc ct)]
      _ -> pure []

isImplicitParamDecl :: Decl -> Bool
isImplicitParamDecl decl =
  case peelDeclSourceSpan decl of
    DeclImplicitParam {} -> True
    _ -> False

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

-- | Solve one wanted constraint of the body against the new bindings.
--
-- The name of an implicit parameter determines its type, so the wanted type
-- must unify with the bound type. A wanted class constraint @IP "x" a@, as
-- from @ip \@"x"@, is the implicit parameter @?x :: a@.
solveBoundImplicitParam :: [(Text, TcType)] -> Ct -> TcM [Ct]
solveBoundImplicitParam bound ct = do
  predicate <- zonkImplicitParamPred (ctPred ct)
  case predicate of
    IParamPred name ty
      | Just boundTy <- lookup name bound -> do
          ev <- freshEvVar
          -- The binding has the bound type and the use has the wanted type.
          -- A given equality can be the only proof that they are equal, so
          -- the evidence has the cast of that proof. The evidence of an
          -- implicit parameter is its value.
          bindEvidence (ctEvVar ct) (EvCast (EvGiven (IParamPred name boundTy)) (Sym (CoVar ev)))
          pure [mkWantedCt (EqPred ty boundTy) ev (ctOrigin ct) (ctLoc ct)]
    _ -> pure [ct]

distinctLocalBinders :: [UnqualifiedName] -> TcM [UnqualifiedName]
distinctLocalBinders = fmap snd . foldM addBinder (Set.empty, [])
  where
    addBinder (keys, binders) binder = do
      key <- resolvedLocalTermKey binder
      if Set.member key keys
        then pure (keys, binders)
        else pure (Set.insert key keys, binders <> [binder])

-- | Annotate the local bindings of a group. The set gives the binders that
-- the group generalized, which excludes the binders with a signature.
annotateLocalBindingDecls :: Set.Set Entity -> [(UnqualifiedName, TcBinder)] -> [Decl] -> TcM [Decl]
annotateLocalBindingDecls generalized binders decls = do
  binderEntries <- Map.fromList <$> mapM binderEntry binders
  mapM (annotateLocalBindingDecl generalized binderEntries) decls
  where
    binderEntry (name, binder) = do
      key <- resolvedLocalTermKey name
      pure (key, binder)

-- | Annotate a local binding with its checked type. A binding of one name
-- gets the type of its binder.
--
-- A pattern binding with other binders already records the type of its
-- right-hand side. The binders of a generalized group can be polymorphic.
-- Then the right-hand side abstracts over the type variables of all its
-- binders, and each binder abstracts only over the ones that its own type
-- mentions, as at the top level. Each binder records the type arguments
-- that instantiate the right-hand side for it. A type variable that the
-- binder does not mention gets an undetermined type.
--
-- A strict pattern is matched before the body, at one instance of the
-- right-hand side. The type variables are not constrained, thus each type
-- argument of this instance is an undetermined type. The pattern records
-- the instance, as in 'inferStrictSignatureBind'.
annotateLocalBindingDecl :: Set.Set Entity -> Map Entity TcBinder -> Decl -> TcM Decl
annotateLocalBindingDecl generalized binders decl =
  case decl of
    DeclTc pending (DeclValue (PatternBind mult pat rhs))
      | Nothing <- patternBinderName pat -> do
          keys <- patternBinderKeyList pat
          let schemes = [(name, scheme) | (name, key) <- zip (patternBinderNames pat) keys, Set.member key generalized, Just (TcIdBinder scheme _) <- [Map.lookup key binders]]
              rhsTyVars = List.nub (concat [tyVars | (_, ForAll tyVars _ _) <- schemes])
          if null rhsTyVars
            then pure decl
            else do
              pendings <- mapM (binderPending rhsTyVars) schemes
              let pending' = foldr TcForAllTy pending rhsTyVars
                  pat' = reannotatePatternBinders pendings pat
              strictPat <-
                if patternIsStrict pat
                  then do
                    forceArgs <- mapM (undeterminedTypeOfKind <=< zonkType . tvKind) rhsTyVars
                    rhsTy <- zonkType pending
                    let forceTy = applySubst (Map.fromList (zip (map tvUnique rhsTyVars) forceArgs)) rhsTy
                        force = TcAnnotation forceTy [] forceArgs [] [] [] 0
                    pure (PTc PatternInstantiation (PTc (PatternType (fromTcAnnotation force)) pat'))
                  else pure pat'
              pure (DeclTc pending' (DeclValue (PatternBind mult strictPat rhs)))
    DeclSourceSpan ann inner -> DeclSourceSpan ann <$> annotateLocalBindingDecl generalized binders inner
    DeclTc ann inner -> DeclTc ann <$> annotateLocalBindingDecl generalized binders inner
    DeclError ann inner -> DeclError ann <$> annotateLocalBindingDecl generalized binders inner
    DeclValue (PatternBind _ pat _)
      | Nothing <- patternBinderName pat -> pure decl
    DeclValue valueDecl ->
      do
        keys <- valueDeclBinderKeys valueDecl
        case keys of
          key : _
            | Just binder <- Map.lookup key binders ->
                pure (DeclTc (binderType binder) decl)
          _ -> pure decl
    _ -> pure decl
  where
    binderPending rhsTyVars (name, ForAll tyVars _ body) = do
      typeArgs <- mapM (typeArgument tyVars) rhsTyVars
      pure (unqualifiedNameText name, TcAnnotation body tyVars typeArgs [] [] [] 0)
    typeArgument tyVars tyVar
      | tyVar `elem` tyVars = pure (TcTyVar tyVar)
      | otherwise = undeterminedTypeOfKind =<< zonkType (tvKind tyVar)

binderType :: TcBinder -> TcType
binderType (TcIdBinder scheme _) = schemeToType scheme
binderType (TcMonoIdBinder ty) = ty

valueDeclBinderKeys :: ValueDecl -> TcM [Entity]
valueDeclBinderKeys valueDecl =
  case valueDecl of
    FunctionBind name _ -> (: []) <$> resolvedLocalTermKey name
    PatternBind _ pat _ -> patternBinderKeyList pat

monomorphicBinder :: Map Entity TypeScheme -> Map Entity TcType -> UnqualifiedName -> TcM (UnqualifiedName, TcBinder)
monomorphicBinder sigs placeholders name =
  do
    key <- resolvedLocalTermKey name
    case Map.lookup key sigs of
      Just scheme -> pure (name, localSchemeBinder scheme)
      Nothing -> do
        ty <- maybe freshMetaTv zonkType (Map.lookup key placeholders)
        pure (name, TcMonoIdBinder ty)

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
      ev <- freshEvVar
      let bodyCt = mkWantedCt (EqPred bodyTy resultTy) ev (AppOrigin sp) sp
      pure (annotateFunCast resultTy ev body', bodyCts <> simpleWanted bodyCt)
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
      ev <- freshEvVar
      let conditionCt = mkWantedCt (EqPred conditionTy boolTy) ev (AppOrigin sp) sp
      (more', result, cts) <- inferGuardQualifiers inferExpr sp resultTy more rest
      pure (GuardExpr (annotateFunCast boolTy ev condition') : more', result, conditionCts <> simpleWanted conditionCt <> cts)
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

placeholderFor :: Map Entity TypeScheme -> Map Entity TcType -> UnqualifiedName -> TcM (UnqualifiedName, Entity, TcType)
placeholderFor sigs shapes name = do
  key <- resolvedLocalTermKey name
  ty <- case (Map.lookup key sigs, Map.lookup key shapes) of
    (Just scheme, _) -> pure (typeSchemeBody scheme)
    (Nothing, Just shape) -> pure shape
    (Nothing, Nothing) -> freshMetaTv
  pure (name, key, ty)

withLocalPlaceholders :: Map Entity TypeScheme -> [(UnqualifiedName, Entity, TcType)] -> TcM a -> TcM a
withLocalPlaceholders sigs placeholders =
  withLocalBinders
    [ (name, maybe (TcMonoIdBinder ty) localSchemeBinder (Map.lookup key sigs))
    | (name, key, ty) <- placeholders
    ]

withLocalBinders :: [(UnqualifiedName, TcBinder)] -> TcM a -> TcM a
withLocalBinders [] action = action
withLocalBinders ((name, binder) : rest) action =
  extendResolvedTermEnv name binder (withLocalBinders rest action)

withReboundLocalBinders :: [(UnqualifiedName, TcBinder)] -> TcM a -> TcM a
withReboundLocalBinders [] action = action
withReboundLocalBinders ((name, binder) : rest) action = do
  key <- resolvedLocalTermKey name
  rebindTermEnv key binder (withReboundLocalBinders rest action)

-- | The binders of a generalized local group. The bindings without a
-- signature that the monomorphism restriction does not restrict are
-- generalized together, over one shared set of type variables.
generalizedBinders :: GroupQuantification -> Map Entity TypeScheme -> Map Entity TcType -> LocalResiduals -> [UnqualifiedName] -> TcM [(UnqualifiedName, TcBinder)]
generalizedBinders quantification sigs placeholders residuals binders = do
  classified <- traverse classify binders
  schemes <- generalizeGroupAndCommit quantification (localResidualMonoMetas residuals) [(ty, preds) | Right (_, ty, preds) <- classified]
  depths <- sequence [binderDepths name preds | Right (name, _, preds) <- classified]
  pure (assemble classified (zipWith withPredDepths depths schemes))
  where
    -- A predicate of a nested context is deeper in the type of a binder by
    -- the number of the parameters of the binder (see 'schemePredDepths').
    binderDepths name preds
      | null (localResidualNested residuals) = pure []
      | otherwise = do
          key <- resolvedLocalTermKey name
          let arity = Map.findWithDefault 0 key (localResidualArities residuals)
          -- Equal predicates can have different depths. The smallest
          -- depth is the first context that an application reaches.
          pure
            [ if null found then 0 else arity + minimum found
            | predicate <- preds,
              let found = [depth | (known, depth) <- localResidualNested residuals, equalPred known predicate]
            ]
    classify name = do
      key <- resolvedLocalTermKey name
      case Map.lookup key sigs of
        Just scheme ->
          pure (Left (name, localSchemeBinder scheme))
        Nothing ->
          case Map.lookup key placeholders of
            Nothing -> do
              ty <- freshMetaTv
              pure (Left (name, TcMonoIdBinder ty))
            Just ty ->
              pure (Right (name, ty, MonoidMap.get key (localResidualPreds residuals)))
    assemble classified schemes =
      case (classified, schemes) of
        ([], _) -> []
        (Left fixed : rest, _) -> fixed : assemble rest schemes
        (Right (name, _, _) : rest, scheme : moreSchemes) -> (name, localSchemeBinder scheme) : assemble rest moreSchemes
        (Right (name, ty, _) : rest, []) -> (name, TcMonoIdBinder ty) : assemble rest []

-- | Residual constraints of a local binding group after the group solve.
data LocalResiduals = LocalResiduals
  { -- | Predicates that each generalized binder abstracts over.
    localResidualPreds :: MonoidMap Entity [Pred],
    -- | Constraints that the enclosing scope must solve.
    localResidualOuterCts :: [Ct],
    -- | Implications that the enclosing scope must solve.
    localResidualImplications :: [Implication],
    -- | Meta-variables that a retained constraint keeps monomorphic.
    --
    -- A constraint that the group cannot abstract over, such as an
    -- equality, is solved by the enclosing scope. Generalizing a
    -- meta-variable that such a constraint mentions would turn it into a
    -- skolem the enclosing scope can never fix, so the group leaves it
    -- alone; a later use of the binder settles it.
    localResidualMonoMetas :: [Unique],
    -- | The predicates of nested contexts that the binders abstract over,
    -- each with its nested depth (see 'ctNestedDepth').
    localResidualNested :: [(Pred, Int)],
    -- | The number of parameters of each function binder.
    localResidualArities :: Map Entity Int
  }

-- | The context that a partial signature gives its binder.
data ShapeContext = ShapeContext
  { -- | Whether the context has the extra-constraints wildcard.
    shapeExtraConstraints :: !Bool,
    -- | The predicates that the context writes.
    shapePreds :: ![Pred]
  }

-- | Split the residual constraints of a local binding group.
--
-- A constraint on a type variable that a function binder generalizes
-- becomes a parameter of that binder, as in GHC. Such a constraint is a
-- class constraint, a constraint whose head is a type family, such as
-- @1 <= n@, or an equality that waits on a type family application. The monomorphism
-- restriction keeps the constrained type variables of a pattern binding or
-- a zero-argument binding monomorphic, and its other type variables still
-- generalize. All other constraints go to the enclosing scope.
--
-- As in GHC, a partial signature without the extra-constraints wildcard only
-- lets its group abstract over the constraints that a written context gives.
-- Each other constraint goes to the enclosing scope too. The group still
-- quantifies the type variables of such a constraint. Thus the enclosing
-- scope cannot fix them, and it reports the constraint.
partitionLocalResiduals :: Map Entity ShapeContext -> Set.Set Entity -> Map Entity TcType -> [DeclGroup] -> [UnqualifiedName] -> SolveResult -> TcM LocalResiduals
partitionLocalResiduals shapeContexts binderSet placeholders groups binders solveResult = do
  isFamily <- isTypeFamilyTyCon
  -- The monomorphism restriction does not apply to a binder with a context
  -- in its signature, as in GHC. The extra-constraints wildcard is a context.
  let hasContext shape = shapeExtraConstraints shape || not (null (shapePreds shape))
  restrictedBinders' <- (`Set.difference` Map.keysSet (Map.filter hasContext shapeContexts)) <$> restrictedBinderKeys groups
  -- As in GHC, the group can abstract over a wanted that a pattern branch
  -- holds (see 'floatableWanteds'). A restricted group abstracts over no
  -- constraint, thus each wanted of its implications stays there.
  -- This step can give a meta variable a solution, thus it comes before the
  -- zonk of the other residuals.
  (leaving, implications) <-
    if Set.null restrictedBinders'
      then floatableWanteds (srImplications solveResult)
      else pure ([], srImplications solveResult)
  solvedResiduals <- mapM zonkCtPred (srResidual solveResult <> inertDicts (srInerts solveResult))
  -- A stuck equality that the group cannot abstract over can have a part
  -- that it can abstract over. The parts keep fewer meta-variables
  -- monomorphic (see 'splitStuckEquality').
  splitResiduals <- mapM zonkCtPred . concat =<< mapM (splitUnabstractable isFamily) solvedResiduals
  -- The monomorphism restriction applies to the type variables of the
  -- simplified constraints, as in GHC. The solver keeps a class wanted
  -- whole when it cannot solve all the context of its instance. With
  -- @instance C m => C (T i m)@, the wanted @C (T i0 m0)@ constrains only
  -- @m0@, thus a restricted binder still generalizes @i0@.
  simpleResidualCts <-
    if Set.null restrictedBinders'
      then pure splitResiduals
      else concat <$> mapM (simplifyByInstances reductionFuel) splitResiduals
  floated <- filter (canAbstract isFamily) <$> mapM zonkCtPred leaving
  let residualCts = simpleResidualCts <> floated
      floatedEvidence = map ctEvVar floated
      isFloated ct = ctEvVar ct `elem` floatedEvidence
  -- An implication that is not solved goes to the enclosing scope. As in
  -- GHC, the group does not quantify a meta variable that it mentions: the
  -- enclosing scope can still fix it.
  implicationMetas <- concatMap (predKindedMetaVars . ctPred) <$> mapM zonkCtPred (implicationResiduals (removeImplicationWanteds floatedEvidence implications))
  -- The enclosing scope also gets each constraint that mentions a skolem of
  -- a scope below the group (see 'partitionTrappedCts').
  trappedEvidence <- map ctEvVar . fst <$> partitionTrappedCts residualCts
  -- The meta-variables of an enclosing scope are fixed for this group.
  -- See 'TcLevel'.
  envMetaVars <- filterM isOuterMeta (nubOrd (concatMap (predKindedMetaVars . ctPred) residualCts))
  typeBinderInfos <- traverse (binderMetaInfo placeholders) binders
  arities <- concat <$> mapM groupArity groups
  -- The partial signatures that limit the constraints of the group.
  let limitingShapes = Map.filter (not . shapeExtraConstraints) shapeContexts
      groupContext = concatMap shapePreds (Map.elems shapeContexts)
  -- The binders that must not abstract over a constraint, for each
  -- constraint. A constraint that no context of the group gives has all
  -- binders.
  forbiddenOwners <-
    if Map.null limitingShapes
      then pure Map.empty
      else fmap Map.fromList . forM residualCts $ \ct -> do
        givenByGroup <- contextGives groupContext ct
        forbidden <-
          if givenByGroup
            then Set.fromList . map fst <$> filterM (\(_, shape) -> not <$> contextGives (shapePreds shape) ct) (Map.toList limitingShapes)
            else pure binderSet
        pure (ctEvVar ct, forbidden)
  -- Haskell 2010 rule 1 restricts a whole declaration group: when one
  -- binding of the group is a pattern binding or a binding without
  -- arguments and without a signature, no binder of the group abstracts
  -- over a constraint. The local bindings here are one dependency
  -- component, which is that group. In the @SqlSelect@ instance of
  -- @esqueleto@, @x = getType processRow@ and @processRow@ are one group,
  -- thus @processRow@ does not abstract over @SqlSelect b a@.
  let restricted
        | Set.null restrictedBinders' = restrictedBinders'
        | otherwise = Set.union restrictedBinders' (Set.fromList (map fst typeBinderInfos))
  -- A constraint the group cannot abstract over, such as an equality, is
  -- left to the enclosing scope. Its meta-variables must stay
  -- meta-variables: the enclosing scope solves the constraint by fixing
  -- them, which a quantified skolem would make impossible.
  let abstractable ct = canAbstract isFamily ct && ctEvVar ct `notElem` trappedEvidence
      monoMetaVars =
        Set.toList
          ( Set.fromList
              ( [ unique
                | ct <- residualCts,
                  not (abstractable ct),
                  unique <- predKindedMetaVars (ctPred ct),
                  unique `Set.notMember` envMetaSet
                ]
                  <> filter (`Set.notMember` envMetaSet) implicationMetas
              )
          )
      envMetaSet = Set.fromList envMetaVars
      fixedMetaSet = Set.fromList (envMetaVars ++ monoMetaVars)
      -- A kind argument of a predicate is a part of it too. In @SingKind
      -- ('KProxy :: KProxy k)@ only the kind @k@ is open, and the binder
      -- whose type has a variable of kind @k@ owns the predicate.
      generalizableMetas predicate = filter (`Set.notMember` fixedMetaSet) (predKindedMetaVars predicate)
      -- A binder also owns the type variables that a class constraint
      -- connects to its own type variables, as GHC grows the quantified
      -- variables. In @f v = composeFilter addHeader@ with @f :: () -> m
      -- ()@, the constraint @FilterMonad c m@ connects @c@ to @m@, so @f@
      -- also abstracts over @HasHeaders c@.
      classMetaSets = [generalizableMetas (ctPred ct) | ct <- residualCts, abstractable ct]
      growMetas metas =
        let grown = Set.unions (metas : [Set.fromList connected | connected <- classMetaSets, any (`Set.member` metas) connected])
         in if Set.size grown == Set.size metas then metas else growMetas grown
      binderInfos = [(key, Set.toList (growMetas (Set.fromList binderMetas))) | (key, binderMetas) <- typeBinderInfos]
      ownersOf metas = [key | (key, binderMetas) <- binderInfos, any (`elem` binderMetas) metas]
      classConstraintsOf cts = [(generalizable, ownersOf generalizable) | ct <- cts, abstractable ct, let generalizable = generalizableMetas (ctPred ct), not (null generalizable)]
      -- The restriction does not apply to a wanted of a nested context
      -- that the binding does not reach (see 'ctNestedDepth'). In GHC, the
      -- quantifier of that context stays in the type of the binding. With
      -- @via :: T -> forall a. C a => a -> Int@, the binding @eq = via@
      -- has the type @T -> forall a. C a => a -> Int@. Here, its scheme is
      -- @forall a. C a => T -> a -> Int@.
      --
      -- A type variable that an other constraint of a restricted binder
      -- constrains stays monomorphic. Thus a nested wanted that mentions
      -- such a variable is a constraint like the others.
      (nestedCts, plainCts) = List.partition (\ct -> ctNestedDepth ct > 0 && abstractable ct) residualCts
      settleNested plain candidates =
        let (_, constrained) = restrictedGroupOf (classConstraintsOf plain) restricted
            (free, held) = List.partition (not . any (`Set.member` constrained) . generalizableMetas . ctPred) candidates
         in if null held then (plain, free) else settleNested (plain <> held) free
      (constrainingCts, reachedCts) = settleNested plainCts nestedCts
      reachedEvidence = map ctEvVar reachedCts
      classConstraints = classConstraintsOf constrainingCts
      -- Haskell 2010 rule 1 keeps the constrained type variables of a
      -- restricted group monomorphic. A binder that shares such a variable
      -- belongs to the restricted group too, so its constraints also keep
      -- their variables monomorphic: in @f x = g (m * x)@ with @m =
      -- fromIntegral (h (f undefined))@, the result variable of @f@ stays
      -- open because @m@ constrains it. The unconstrained type variables of
      -- every binder still generalize.
      restrictedGroupOf constraints group =
        let constrained = Set.fromList (concat [metas | (metas, owners) <- constraints, any (`Set.member` group) owners])
            group' = Set.union restricted (Set.fromList (ownersOf (Set.toList constrained)))
         in if group' == group then (group, constrained) else restrictedGroupOf constraints group'
      (restrictedBinders, constrainedMetaVars) = restrictedGroupOf classConstraints restricted
      step (preds, outerCts, givens) ct =
        let predicate = ctPred ct
            generalizable = generalizableMetas predicate
            owners = ownersOf generalizable
         in if null generalizable || null owners || not (abstractable ct) || any (`Set.member` Map.findWithDefault Set.empty (ctEvVar ct) forbiddenOwners) owners || (any (`Set.member` restrictedBinders) owners && ctEvVar ct `notElem` reachedEvidence)
              then (preds, outerCts ++ [ct], givens)
              else (foldr (MonoidMap.adjust (addPredicate predicate)) preds owners, outerCts, givens ++ [ct])
      -- Each occurrence of a predicate gets evidence from the same given.
      -- Thus a binder abstracts over one dictionary for each distinct
      -- predicate, as a top-level binding does. Each use of the binder
      -- gives one wanted constraint for each predicate of its scheme. If
      -- equal predicates stay, the count increases at each level of a chain
      -- of local bindings.
      addPredicate predicate known
        | any (equalPred predicate) known = known
        | otherwise = known <> [predicate]
      (localPreds, outer, givenCts) = foldl step (MonoidMap.empty, [], []) residualCts
      -- Two equal predicates can have different kind arguments: one has the
      -- kind argument of the promoted @(:)@ and the other leaves it out. The
      -- evidence names the predicate that the binder abstracts over.
      abstracted predicate = fromMaybe predicate (List.find (equalPred predicate) (map ctPred givenCts))
  forM_ givenCts $ \ct ->
    bindEvidence (ctEvVar ct) $ case abstracted (ctPred ct) of
      predicate@EqPred {} -> EvCoercion (GivenCo predicate)
      predicate -> EvGiven predicate
  pure
    LocalResiduals
      { localResidualPreds = localPreds,
        -- A wanted of an implication that no binder abstracts over is not a
        -- simple wanted of the enclosing scope. It stays in its implication.
        localResidualOuterCts = filter (not . isFloated) outer,
        localResidualImplications = removeImplicationWanteds [ctEvVar ct | ct <- givenCts, isFloated ct] implications,
        localResidualMonoMetas = Set.toList (Set.fromList monoMetaVars <> constrainedMetaVars),
        localResidualNested = [(ctPred ct, ctNestedDepth ct) | ct <- givenCts, ctNestedDepth ct > 0, not (any (plainTwin ct) givenCts)],
        localResidualArities = Map.fromList arities
      }
  where
    -- Whether a written context proves a constraint. A proof that gives a
    -- meta-variable a type does not count: the binder quantifies it.
    contextGives context ct
      | null context = pure False
      | otherwise = do
          predicates <- mapM zonkPred context
          if any (equalPred (ctPred ct)) predicates
            then pure True
            else case ctPred ct of
              EqPred {} -> pure False
              predicate -> tcSpeculate $ do
                result <- solveDictWithGivens predicates ct
                after <- zonkPred predicate
                pure $ case result of
                  DictSolved -> equalPred after predicate
                  DictStuck _ -> False
    zonkCtPred ct = do
      predicate <- zonkPred (ctPred ct)
      pure (ct {ctPred = predicate})
    plainTwin ct other = ctNestedDepth other == 0 && equalPred (ctPred other) (ctPred ct)
    -- The number of parameters of a function binder.
    groupArity group =
      case group of
        MergedFunctionBind name _ (match : _) -> functionArity name match
        MergedFunctionBind {} -> pure []
        SingleDecl decl ->
          case peelDeclSourceSpan decl of
            DeclValue (FunctionBind name (match : _)) -> functionArity name match
            _ -> pure []
    functionArity name match = do
      key <- resolvedLocalTermKey name
      pure [(key, length (matchPats match))]
    -- A chain of instance contexts is short. The limit stops a chain
    -- that does not end.
    reductionFuel = 20 :: Int
    -- A given of the enclosing scope that can match the wanted after its
    -- meta variables get types solves the wanted later. As in GHC, an
    -- instance does not reduce such a wanted. In @f x = x < n where n =
    -- intVal p@ with the given @K a n@, the wanted @K a0 n@ waits for
    -- @a0 := a@. The instance @(S a, L a n) => K a n@ must not replace it
    -- with @S a0@ and @L a0 n@.
    simplifyByInstances fuel ct =
      case ctPred ct of
        ClassPred {} | fuel > 0, not (null (predKindedMetaVars (ctPred ct))) -> do
          -- The solver stopped this wanted at its depth limit. It stays whole,
          -- because its parts grow without end too.
          overflowed <- reductionOverflowed (ctPred ct)
          reduced <- if overflowed then pure Nothing else reduceByInstance WaitForGivens [] ct
          case reduced of
            Just parts -> concat <$> (mapM zonkCtPred parts >>= mapM (simplifyByInstances (fuel - 1)))
            Nothing -> pure [ct]
        _ -> pure [ct]
    splitUnabstractable isFamily ct =
      case ctPred ct of
        EqPred {} | not (canAbstract isFamily ct) -> splitStuckEquality ct
        _ -> pure [ct]
    -- Whether a binder can abstract over a constraint. Each other
    -- constraint goes to the enclosing scope.
    --
    -- An equality that keeps givens waits for them, not for a use of the
    -- binder. If the binder abstracts over it and has no use, a false
    -- equality gets no error.
    canAbstract isFamily ct =
      case ctPred ct of
        ClassPred {} -> True
        IrredPred {} -> True
        EqPred left right -> null (ctBranchGivens ct) && (quantifiableEquality isFamily left right || kindedFamilyEquality isFamily left right)
        _ -> False
    -- The kinds of the type variables of a binder are a part of its type.
    binderMetaInfo placeholderMap name = do
      key <- resolvedLocalTermKey name
      ty <- maybe (pure Nothing) (fmap Just . zonkType) (Map.lookup key placeholderMap)
      metas <- reachableKindMetas (maybe [] typeMetaVars ty)
      pure (key, metas)

-- | Whether an equality waits on a type family application that has a
-- meta-variable only in a kind argument, as @DemoteRep ('KProxy :: KProxy
-- k) ~ t MetaType@ in @propellor@. A use of the binder gives the kind, as
-- for 'quantifiableEquality'.
kindedFamilyEquality :: (TyCon -> Bool) -> TcType -> TcType -> Bool
kindedFamilyEquality isFamily left right = any familyOfMeta [left, right]
  where
    familyOfMeta ty =
      case ty of
        TcTyConApp tyCon kindArguments arguments -> isFamily tyCon && not (null (concatMap typeMetaVars (kindArguments <> arguments)))
        _ -> False

-- | The meta-variables of a predicate, with the meta-variables of its kind
-- arguments.
predKindedMetaVars :: Pred -> [Unique]
predKindedMetaVars predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> concatMap typeMetaVars (classKindArguments <> arguments)
    EqPred left right -> typeMetaVars left <> typeMetaVars right
    IParamPred _ payload -> typeMetaVars payload
    IrredPred constraint -> typeMetaVars constraint
    QuantifiedPred _ antecedents consequent -> concatMap predKindedMetaVars antecedents <> predKindedMetaVars consequent

-- | Binders that the monomorphism restriction applies to: pattern bindings
-- and function bindings without arguments.
--
-- With @NoMonomorphismRestriction@, GHC generalizes a binding without
-- arguments like a function binding. In @jose@, @reconsIso = iso (view
-- recons) (view recons)@ is used at two types in one expression. Only a
-- pattern binding with a pattern that is not a variable stays restricted.
restrictedBinderKeys :: [DeclGroup] -> TcM (Set.Set Entity)
restrictedBinderKeys groups = do
  restriction <- tcMonomorphismRestriction
  if restriction
    then Set.fromList . concat <$> mapM restrictedKeys groups
    else Set.fromList . concat <$> mapM complexPatternKeys groups
  where
    complexPatternKeys group =
      case group of
        SingleDecl decl ->
          case peelDeclSourceSpan decl of
            DeclValue (PatternBind _ pat _)
              | not (isVariablePattern pat) -> patternBinderKeyList pat
            _ -> pure []
        MergedFunctionBind {} -> pure []
    isVariablePattern pat =
      case pat of
        PSourceSpan _ inner -> isVariablePattern inner
        PTc _ inner -> isVariablePattern inner
        PParen inner -> isVariablePattern inner
        PVar {} -> True
        _ -> False
    restrictedKeys group =
      case group of
        MergedFunctionBind name _ (match : _)
          | null (matchPats match) -> (: []) <$> resolvedLocalTermKey name
        MergedFunctionBind {} -> pure []
        SingleDecl decl ->
          case peelDeclSourceSpan decl of
            DeclValue (PatternBind _ pat _) -> patternBinderKeyList pat
            DeclValue (FunctionBind name (match : _))
              | null (matchPats match) -> (: []) <$> resolvedLocalTermKey name
            _ -> pure []

-- | Free meta-variables of a zonked type.
typeMetaVars :: TcType -> [Unique]
typeMetaVars ty =
  case ty of
    TcMetaTv unique -> [unique]
    TcArrowTy -> []
    TcTyLit {} -> []
    TcTyVar _ -> []
    TcKindedTyCon _ kindArgs -> concatMap typeMetaVars kindArgs
    TcTyConApp _ kindArgs args -> concatMap typeMetaVars kindArgs <> concatMap typeMetaVars args
    TcFunTy a b -> typeMetaVars a ++ typeMetaVars b
    TcForAllTy _ body -> typeMetaVars body
    TcQualTy ps body -> concatMap predMetaVars ps ++ typeMetaVars body
    TcAppTy f a -> typeMetaVars f ++ typeMetaVars a

-- | The type variables that the signatures of a local group scope over
-- their bindings, by binder.
type ScopedSigs = Map Entity (Map Text (TyVarId, TcType))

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
  let (polymorphic, monomorphic) = partition (isPolymorphicType . snd) bindings
  cts <- traverseSimpleWanteds (\simple -> foldM (tiePatternPlaceholder placeholders) simple monomorphic) (rhsCts {wcSimple = rhsWanted} <> patternCts)
  schemes <- Map.fromList <$> mapM (\(name, ty) -> (,typeSchemeFromType ty) <$> resolvedLocalTermKey name) polymorphic
  -- The declaration records the type of the right-hand side.
  -- 'annotateLocalBindingDecl' generalizes it with the group.
  pure (DeclTc rhsTy (DeclValue (PatternBind mult pat' rhs')), cts, schemes)
  where
    isPolymorphicType ty =
      case ty of
        TcForAllTy {} -> True
        TcQualTy {} -> True
        _ -> False
    solveFamilyEquality family constraint = case ctPred constraint of
      EqPred left right -> do
        left' <- zonkType left
        right' <- zonkType right
        if typeMentionsFamily family left' || typeMentionsFamily family right'
          then do
            result <- solveEquality constraint
            pure $ case result of
              EqSolved -> []
              EqStuck stuck -> [stuck]
              EqError _ -> [constraint]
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
            then do
              ev <- freshEvVar
              pure (Just (name, target, mkWantedCt (EqPred ty target) ev (LetOrigin sourceSpan) sourceSpan))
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

-- | The binder of a pattern @!x@ and its signature, when @x@ has one.
strictBinderSignature :: Map Entity TypeScheme -> Pattern -> TcM (Maybe (UnqualifiedName, TypeScheme))
strictBinderSignature sigs pat =
  case strictPatternBinderName pat of
    Nothing -> pure Nothing
    Just name -> do
      key <- resolvedLocalTermKey name
      pure ((name,) <$> Map.lookup key sigs)
  where
    strictPatternBinderName pattern' =
      case pattern' of
        PSourceSpan _ inner -> strictPatternBinderName inner
        PTc _ inner -> strictPatternBinderName inner
        PParen inner -> strictPatternBinderName inner
        PStrict inner -> patternBinderName inner
        _ -> Nothing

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
    wantedForce predicate = do
      evidence <- freshEvVar
      pure (mkWantedCt predicate evidence (LetOrigin Nothing) Nothing)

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

-- | Check the body of a local binding with a signature one level deeper,
-- with the variables of the signature at that level. The scope of these
-- variables is the body. Thus a meta variable of the enclosing scopes is
-- outside their scope (see 'rejectEscapingSignatureVariables').
withSignatureScope :: TypeScheme -> TcM a -> TcM a
withSignatureScope (ForAll tyVars _ _) action =
  pushTcLevel (setSkolemLevel tyVars >> action)

-- | Solve the equalities of a local binding with a signature before its
-- escape check, as for a higher-rank argument. A deferred equality @t0 ~
-- c@ would otherwise unify the outer meta variable @t0@ with the signature
-- variable @c@ only after the check. Nothing is solved when the signature
-- has no variable.
solveEscapeEqualities :: TypeScheme -> [Ct] -> TcM [Ct]
solveEscapeEqualities (ForAll tyVars predicates _) cts
  | null tyVars = pure cts
  | otherwise = do
      let (equalityCts, otherCts) = partition isEqualityCt cts
      residualEqualities <- concat <$> mapM solveEqualityCt (branchEqualitiesLast equalityCts)
      pure (residualEqualities <> otherCts)
  where
    isEqualityCt ct =
      case ctPred ct of
        EqPred {} -> True
        _ -> False

    solveEqualityCt ct = do
      result <- withGivenPredicates predicates (solveEquality ct)
      pure $ case result of
        EqSolved -> []
        EqStuck stuck -> [stuck]
        EqError _ -> [ct]

-- | Put the equalities that left a scope with its givens after the other
-- equalities, as the solver does (see 'Aihc.Tc.Solve.addWork'). The other
-- equalities can fix a meta variable that such an equality mentions, and
-- the givens then prove it. If it came first, it would fix the meta
-- variable without the rewrites of the givens. In @case (trial r \\\\
-- apSingleHas, ...) of (Left us, _) -> VApS us@ in a local binding, the
-- argument equality has the given @ApSingle r x .- l ~ ApSingle (r .- l)
-- x@. The use @VApS us@ fixes the type of @us@ to @ApSingle (r .- l) x@,
-- and the given proves the argument equality.
branchEqualitiesLast :: [Ct] -> [Ct]
branchEqualitiesLast cts =
  let (branchCts, plainCts) = partition (not . null . ctBranchGivens) cts
   in plainCts <> branchCts

-- | Report a type variable of a local signature that escapes its scope.
--
-- A type variable of the signature @g :: c -> c@ is rigid in the body of
-- @g@ only. A binding of the enclosing scope that is not generalized, as
-- under MonoLocalBinds, has a meta variable in its type. A use of that
-- binding in the body of @g@ must not unify the meta variable with @c@:
-- the binding is outside the scope of @c@. GHC rejects this program. The
-- meta variable has a lower level than @c@ (see 'withSignatureScope'),
-- thus 'writeMetaTv' records the escape of @c@.
rejectEscapingSignatureVariables :: UnqualifiedName -> TypeScheme -> TcM ()
rejectEscapingSignatureVariables name (ForAll tyVars _ _)
  | null tyVars = pure ()
  | otherwise = do
      escaped <- escapedSkolems tyVars
      unless (null escaped) $
        emitError
          (knownSourceSpan (unqualifiedNameSourceSpan name))
          ( OtherError
              ( "a type variable of the signature of "
                  <> T.unpack (unqualifiedNameText name)
                  <> " escapes its scope"
              )
          )

-- | Solve the simple wanteds of a local binding under its signature (see
-- 'solveWithSigGivens'). The implications of the binding are under the
-- context of the signature too. The implication of the context has no
-- skolems: the check of the signature reports an escape of a signature
-- variable, and the escape message of an implication is about a pattern.
solveUnderSignature :: TypeScheme -> WantedConstraints -> TcM WantedConstraints
solveUnderSignature scheme@(ForAll _ predicates _) wanteds = do
  simple <- (solveWithSigGivens scheme <=< solveEscapeEqualities scheme) (wcSimple wanteds)
  implications <-
    if null predicates || null (wcImplications wanteds)
      then pure (wcImplications wanteds)
      else do
        givenCts <- mapM signatureGiven predicates
        level <- getTcLevel
        pure
          [ Implication
              { implLevel = level,
                implSkolems = [],
                implGivens = givenCts,
                implWanted = mempty {wcImplications = wcImplications wanteds},
                implStatus = Unsolved,
                implSpan = Nothing
              }
          ]
  pure WantedConstraints {wcSimple = simple, wcImplications = implications}

signatureGiven :: Pred -> TcM Ct
signatureGiven predicate = do
  evidence <- freshEvVar
  bindEvidence evidence (EvGiven predicate)
  pure ((mkWantedCt predicate evidence (LetOrigin Nothing) Nothing) {ctFlavor = Given})

-- | Solve the constraints of a local binding under the context of its
-- signature. The desugarer turns the context into dictionary parameters of
-- the binding, so a constraint that the context entails is evidence for a
-- given. Equalities go first so that a dictionary constraint sees the
-- solved meta variables. Whatever stays stuck goes to the enclosing scope,
-- like the constraints of a binding without a signature.
solveWithSigGivens :: TypeScheme -> [Ct] -> TcM [Ct]
solveWithSigGivens (ForAll _ predicates _) cts
  | null predicates = pure cts
  | otherwise = do
      let (equalityCts, dictionaryCts) = partition isEqualityCt cts
      residualEqualities <- concat <$> mapM solveEqualityCt (branchEqualitiesLast equalityCts)
      -- An equality superclass of a wanted must hold, so it can fix a meta
      -- variable of the wanted before the improvement compares it with a
      -- given. For @class (i ~ Ix r rs) => C r rs rs' i | r rs i -> rs'@,
      -- the wanted @C r rs t0 t1@ gives @t1 := Ix r rs@. The given @C r rs
      -- rs (Ix r rs)@ then improves @t0@. These equalities are for
      -- improvement only, so their residuals are dropped.
      entailed <- superClassEqualities dictionaryCts
      mapM_ solveEntailed entailed
      -- A functional dependency of the context can fix a meta variable of
      -- a wanted. The enclosing scope does not improve against these givens.
      improveWithSignature dictionaryCts
      residualDictionaries <- concat <$> mapM solveDictionaryCt dictionaryCts
      givenCts <- mapM signatureGiven predicates
      -- A deferred constraint must retain the context of its signature.
      -- An outer constraint can supply a meta variable solution later.
      let withSignatureGivens ct = ct {ctBranchGivens = givenCts <> ctBranchGivens ct}
      pure (map withSignatureGivens (residualEqualities <> residualDictionaries))
  where
    improveWithSignature dictionaryCts = do
      improved <- improveFunDeps predicates dictionaryCts
      when improved (improveWithSignature dictionaryCts)

    solveEntailed predicate = do
      evidence <- freshEvVar
      void (solveEqualityCt (mkWantedCt predicate evidence (LetOrigin Nothing) Nothing))

    isEqualityCt ct =
      case ctPred ct of
        EqPred {} -> True
        _ -> False

    solveEqualityCt ct = do
      result <- withGivenPredicates predicates (solveEquality ct)
      pure $ case result of
        EqSolved -> []
        EqStuck stuck -> [stuck]
        EqError _ -> [ct]

    solveDictionaryCt ct = do
      result <- solveDictWithGivens predicates ct
      pure $ case result of
        DictSolved -> []
        DictStuck stuck -> [stuck]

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
  ev <- freshEvVar
  -- Keep the proof from the inferred type to the binder type.
  -- A given equality can refine the placeholder. The source expression
  -- keeps its original type.
  let bindCt = mkWantedCt (EqPred rhsTy ty) ev (LetOrigin Nothing) Nothing
  cts <- case signature of
    Just scheme -> do
      residualCts <- solveUnderSignature scheme (simpleWanted bindCt <> rhsCts)
      rejectEscapingSignatureVariables name scheme
      pure residualCts
    Nothing -> pure (rhsCts <> simpleWanted bindCt)
  pure (annotateRhsCast ty ev rhs', ty, cts)

-- | Relate the placeholder of a binder to the type that its binding has.
--
-- A placeholder that is still an unsolved meta variable becomes the type of
-- the binding at once. The binder and its binding then have one type, as in
-- GHC. A wanted equality is not sufficient here: a later use of the binder
-- can fix the placeholder first, and a given can then prove the equality.
-- No cast holds that proof, so the use and the binding would disagree.
tiePlaceholder :: Map Entity TcType -> Entity -> TcType -> [Ct] -> TcM [Ct]
tiePlaceholder placeholders key ty cts =
  case Map.lookup key placeholders of
    Nothing -> pure cts
    Just placeholderTy -> do
      zonkedPlaceholder <- zonkType placeholderTy
      bound <- case zonkedPlaceholder of
        TcMetaTv _ -> isRight <$> unifyTypes zonkedPlaceholder ty
        _ -> unifyOrRestore zonkedPlaceholder
      if bound then pure cts else tieWithEquality placeholderTy
  where
    -- A use of the binder in its own group can give the placeholder a
    -- structure, such as @t1 -> t2@, before the equations give the type
    -- of the binder. Then the two types are unified now, as for a
    -- placeholder that is a meta variable. The evidence of a wanted
    -- equality has no place in the binding: the desugarer puts no cast
    -- between the binder and its equations. If a solver step relates two
    -- parts of the equality through a given or a stuck type family, the
    -- equations and the binder then get different types. If the types
    -- do not unify now, the state goes back and a wanted equality ties
    -- them, as before.
    unifyOrRestore zonkedPlaceholder = do
      before <- saveTcSnapshot
      result <- unifyTypes zonkedPlaceholder ty
      case result of
        Right () -> pure True
        Left _ -> False <$ restoreTcSnapshot before
    tieWithEquality placeholderTy = do
      ev <- freshEvVar
      let eqCt = mkWantedCt (EqPred placeholderTy ty) ev (LetOrigin Nothing) Nothing
      pure (cts ++ [eqCt])

tiePatternPlaceholder :: Map Entity TcType -> [Ct] -> (UnqualifiedName, TcType) -> TcM [Ct]
tiePatternPlaceholder placeholders cts (name, ty) = do
  key <- resolvedLocalTermKey name
  tiePlaceholder placeholders key ty cts

-- | Check the equations of a binder against the type that its uses gave
-- it (see 'inferLocalDeclGroup'). The type is a monotype.
checkMatchesAgainst :: TcType -> [Match] -> TcM ([Match], TcType, WantedConstraints)
checkMatchesAgainst ty [] = pure ([], ty, mempty)
checkMatchesAgainst ty matches@(m0 : _)
  | null (matchPats m0) = do
      results <- forM matches $ \match -> do
        (rhs', rhsTy, rhsCts) <- checkRhs ty (matchRhs match)
        ev <- freshEvVar
        let rhsLocation = (<|>) (rhsSourceSpan (matchRhs match)) (knownSourceSpan (matchSourceSpan match))
            eqCt = mkWantedCt (EqPred rhsTy ty) ev (AppOrigin rhsLocation) rhsLocation
        pure (match {matchRhs = annotateRhsCast ty ev rhs'}, rhsCts <> simpleWanted eqCt)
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
    ev <- freshEvVar
    let rhsLocation = (<|>) (rhsSourceSpan (matchRhs match)) matchSpan
        pats' = map (annotatePatternBindings (pcBindings patCheck)) (pcPatterns patCheck)
        resCt = mkWantedCt (EqPred rhsTy resTy) ev (AppOrigin rhsLocation) rhsLocation
        bodyWanteds = rhsCts <> simpleWanted resCt
    remainingCts <- solvePatternBranch rhsLocation patCheck bodyWanteds
    pure (match {matchPats = pats', matchRhs = annotateRhsCast resTy ev rhs'}, remainingCts)

unifyMatchRhs :: InferExpr -> TcType -> Match -> TcM (Match, WantedConstraints)
unifyMatchRhs inferExpr expectedTy match = do
  (rhs', rhsTy, rhsCts) <- inferRhsWithLocals inferExpr (matchRhs match)
  ev <- freshEvVar
  let rhsLocation = (<|>) (rhsSourceSpan (matchRhs match)) (knownSourceSpan (matchSourceSpan match))
      eqCt = mkWantedCt (EqPred rhsTy expectedTy) ev (AppOrigin rhsLocation) rhsLocation
  pure (match {matchRhs = rhs'}, rhsCts <> simpleWanted eqCt)

rhsSourceSpan :: Rhs body -> Maybe SourceSpan
rhsSourceSpan rhs =
  case rhs of
    UnguardedRhs annotations _ _ _ -> knownSourceSpan annotations
    GuardedRhss annotations _ _ _ -> knownSourceSpan annotations

shouldGeneralizeLocal :: Set.Set Entity -> [Decl] -> TcM Bool
shouldGeneralizeLocal binderSet decls = do
  monoLocal <- tcMonoLocalBinds
  -- A bang does not change the rule. As in GHC, the binders of a strict
  -- pattern can be polymorphic. The binding is then forced at one instance
  -- (see 'annotateLocalBindingDecl').
  if not monoLocal || any hasPartialTypeSig decls
    then pure True
    else do
      freeVars <- freeVarsDecls decls
      typeVariable <- mentionsScopedTypeVariable decls
      let externalVars = Set.toList (Set.difference freeVars binderSet)
      if typeVariable then pure False else allM isClosedVar externalVars

-- | Whether the bindings of a local group use a type variable of an outer
-- scope, such as @a@ in @f :: forall a. ...@. As in GHC, such a group is not
-- closed. In @go = \\case C \@x -> g \@(F a x)@ with @C :: ... -> T r@, the
-- type of @go@ then keeps an open variable for @r@. A use of @go@ gives @a@
-- for @r@, and the givens of the match have the type @F a x@.
--
-- The signatures of the group do not count. A name that the group binds with
-- a @forall@ or a type abstraction does not count.
mentionsScopedTypeVariable :: [Decl] -> TcM Bool
mentionsScopedTypeVariable decls = do
  scoped <- getScopedTyVars
  pure (any (`Map.member` scoped) (used `Set.difference` bound))
  where
    bindings = [decl | decl <- decls, not (isSignature (peelDeclSourceSpan decl))]
    isSignature decl =
      case decl of
        DeclTypeSig {} -> True
        _ -> False
    used = names usedNames
    bound = names boundNames
    names walker = Set.fromList (concatMap (runCollect (walk walker)) bindings)
    usedNames, boundNames :: Walk (Collect Text)
    usedNames = idWalk {walkPlainNames = False, walkType = \children ty -> collected [unqualifiedNameText name | TVar name <- [ty]] *> children ty}
    boundNames =
      idWalk
        { walkPlainNames = False,
          walkType = \children ty -> collected [tyVarBinderName binder | TForall telescope _ <- [ty], binder <- forallTelescopeBinders telescope] *> children ty,
          walkPattern = \children pat -> collected [tyVarBinderName binder | PTypeBinder binder <- [pat]] *> children pat
        }

-- | Whether a pattern has a bang.
patternIsStrict :: Pattern -> Bool
patternIsStrict pat =
  case pat of
    PSourceSpan _ inner -> patternIsStrict inner
    PTc _ inner -> patternIsStrict inner
    PParen inner -> patternIsStrict inner
    PStrict _ -> True
    _ -> False

isClosedVar :: Entity -> TcM Bool
isClosedVar key = do
  binder <- lookupTermKey key
  pure $
    case binder of
      Just (TcIdBinder _ Closed) -> True
      _ -> False

allM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
allM p = foldM step True
  where
    step False _ = pure False
    step True x = p x

data DeclGroup
  = SingleDecl Decl
  | MergedFunctionBind UnqualifiedName [Decl] [Match]

renderGroup :: DeclGroup -> [Decl]
renderGroup group =
  case group of
    SingleDecl decl -> [decl]
    MergedFunctionBind _ decls _ -> decls

groupValueDecls :: [Decl] -> [DeclGroup]
groupValueDecls [] = []
groupValueDecls (d : ds) =
  case extractFunctionBind d of
    Just (name, matches) ->
      let (sameNameDecls, rest) = span (hasSameName name) ds
          groupDecls = d : sameNameDecls
          allMatches = matches ++ concatMap (maybe [] snd . extractFunctionBind) sameNameDecls
       in MergedFunctionBind name groupDecls allMatches : groupValueDecls rest
    Nothing -> SingleDecl d : groupValueDecls ds

groupBinders :: DeclGroup -> [UnqualifiedName]
groupBinders group =
  case group of
    MergedFunctionBind name _ _ -> [name]
    SingleDecl decl ->
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind name _) -> [name]
        DeclValue (PatternBind _ pat _) -> patternBinderNames pat
        _ -> []

extractFunctionBind :: Decl -> Maybe (UnqualifiedName, [Match])
extractFunctionBind decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name matches) -> Just (name, matches)
    _ -> Nothing

hasSameName :: UnqualifiedName -> Decl -> Bool
hasSameName name decl =
  case extractFunctionBind decl of
    Just (declName, _) -> unqualifiedNameText declName == unqualifiedNameText name
    Nothing -> False

replaceFunctionDeclMatches :: [Match] -> [Decl] -> [Decl]
replaceFunctionDeclMatches matches decls =
  snd (mapAccumL replace matches decls)
  where
    replace remaining decl =
      let count = functionDeclMatchCount decl
          (here, rest) = splitAt count remaining
       in (rest, replaceDeclFunctionMatches here decl)

functionDeclMatchCount :: Decl -> Int
functionDeclMatchCount decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind _ matches) -> length matches
    _ -> 0

replaceDeclFunctionMatches :: [Match] -> Decl -> Decl
replaceDeclFunctionMatches matches decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replaceDeclFunctionMatches matches inner)
    DeclTc ann inner -> DeclTc ann (replaceDeclFunctionMatches matches inner)
    DeclError ann inner -> DeclError ann (replaceDeclFunctionMatches matches inner)
    DeclValue (FunctionBind name _) -> DeclValue (FunctionBind name matches)
    _ -> decl

collectRawSigs :: [Decl] -> TcM (Map Entity Type)
collectRawSigs decls = Map.fromList . concat <$> mapM extractSig decls
  where
    extractSig (DeclTypeSig names ty) =
      mapM (fmap (,ty) . resolvedLocalTermKey) names
    extractSig (DeclSourceSpan _ inner) = extractSig inner
    extractSig (DeclTc _ inner) = extractSig inner
    extractSig (DeclError _ inner) = extractSig inner
    extractSig _ = pure []

patternBinderName :: Pattern -> Maybe UnqualifiedName
patternBinderName (PVar n) = Just n
patternBinderName (PParen inner) = patternBinderName inner
patternBinderName (PSourceSpan _ inner) = patternBinderName inner
patternBinderName (PTc _ inner) = patternBinderName inner
patternBinderName _ = Nothing

freeVarsDecls :: [Decl] -> TcM (Set.Set Entity)
freeVarsDecls decls =
  Set.unions <$> mapM freeVarsDecl decls

freeVarsDecl :: Decl -> TcM (Set.Set Entity)
freeVarsDecl decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name matches) -> do
      vars <- Set.unions <$> mapM freeVarsMatch matches
      binder <- resolvedUnqualifiedTermKey name
      pure (Set.delete binder vars)
    DeclValue (PatternBind _ pat rhs) -> do
      vars <- freeVarsRhs rhs
      patVars <- freeVarsPattern pat
      binders <- patternBinderKeys pat
      pure (Set.difference (vars <> patVars) binders)
    DeclImplicitParam _ expr maybeDecls -> freeVarsRhs (UnguardedRhs noSourceSpan [] expr maybeDecls)
    DeclTypeSig {} -> pure Set.empty
    DeclPatSyn patSyn -> do
      patVars <- freeVarsPattern (patSynDeclPat patSyn)
      builderVars <-
        case patSynDeclDir patSyn of
          PatSynExplicitBidirectional matches -> Set.unions <$> mapM freeVarsMatch matches
          _ -> pure Set.empty
      binder <- resolvedUnqualifiedTermKey (patSynDeclName patSyn)
      pure (Set.delete binder (patVars <> builderVars))
    _ -> pure Set.empty

freeVarsMatch :: Match -> TcM (Set.Set Entity)
freeVarsMatch match = do
  vars <- freeVarsRhs (matchRhs match)
  patVars <- Set.unions <$> mapM freeVarsPattern (matchPats match)
  binders <- Set.unions <$> mapM patternBinderKeys (matchPats match)
  pure (Set.difference (vars <> patVars) binders)

-- | The term variables that a pattern uses: the view functions and the
-- constructors. A constructor can be a pattern synonym of the same group.
freeVarsPattern :: Pattern -> TcM (Set.Set Entity)
freeVarsPattern pat =
  case pat of
    PSourceSpan _ inner -> freeVarsPattern inner
    PTc _ inner -> freeVarsPattern inner
    PParen inner -> freeVarsPattern inner
    PAs _ inner -> freeVarsPattern inner
    PStrict inner -> freeVarsPattern inner
    PIrrefutable inner -> freeVarsPattern inner
    PTypeSig inner _ -> freeVarsPattern inner
    PList match items -> do
      itemVars <- Set.unions <$> mapM freeVarsPattern items
      foldM (flip insertSyntaxTermKey) itemVars (mapMaybe nameResolution (foldMap listMatchNames match))
    PLit match _ -> foldM (flip insertSyntaxTermKey) Set.empty (mapMaybe nameResolution (literalMatchNames match))
    PNegLit match _ -> foldM (flip insertSyntaxTermKey) Set.empty (mapMaybe nameResolution (literalMatchNames match))
    PNPlusK match _ _ -> foldM (flip insertSyntaxTermKey) Set.empty (mapMaybe nameResolution (nPlusKMatchNames match))
    PTuple _ items -> Set.unions <$> mapM freeVarsPattern items
    PUnboxedSum _ _ inner -> freeVarsPattern inner
    PCon name _ subPats -> Set.insert <$> resolvedTermKey name <*> (Set.unions <$> mapM freeVarsPattern subPats)
    PBuiltinCon _ _ subPats -> Set.unions <$> mapM freeVarsPattern subPats
    PInfix lhs name rhs -> Set.insert <$> resolvedTermKey name <*> (Set.union <$> freeVarsPattern lhs <*> freeVarsPattern rhs)
    -- The head of a record pattern is a free variable like the head of a
    -- constructor pattern: a record pattern synonym has to be checked
    -- before the pattern that matches through it.
    PRecord name fields _ -> Set.insert <$> resolvedTermKey name <*> (Set.unions <$> mapM (freeVarsPattern . recordFieldValue) fields)
    PView viewExpr inner -> Set.union <$> freeVarsExpr viewExpr <*> freeVarsPattern inner
    _ -> pure Set.empty

-- | The free variables of a right-hand side. The binders of its where block
-- scope over the body and the block, so they are not free.
freeVarsRhs :: Rhs Expr -> TcM (Set.Set Entity)
freeVarsRhs rhs =
  case rhs of
    UnguardedRhs _ _ expr maybeDecls -> withWhereDecls maybeDecls (freeVarsExpr expr)
    GuardedRhss _ _ alternatives maybeDecls -> withWhereDecls maybeDecls (Set.unions <$> mapM freeVarsGuardedRhs alternatives)
  where
    withWhereDecls maybeDecls bodyVars =
      case maybeDecls of
        Nothing -> bodyVars
        Just decls -> do
          vars <- bodyVars
          declVars <- freeVarsDecls decls
          localBinders <- declBinderKeys decls
          pure (Set.difference (vars <> declVars) localBinders)

freeVarsGuardedRhs :: GuardedRhs Expr -> TcM (Set.Set Entity)
freeVarsGuardedRhs alternative =
  freeVarsGuardQualifiers (guardedRhsGuards alternative) (freeVarsExpr (guardedRhsBody alternative))

-- | The free variables of guard qualifiers and of the body they scope over.
-- A pattern guard or a let guard binds names for the later qualifiers.
freeVarsGuardQualifiers :: [GuardQualifier] -> TcM (Set.Set Entity) -> TcM (Set.Set Entity)
freeVarsGuardQualifiers qualifiers bodyVars =
  case qualifiers of
    [] -> bodyVars
    GuardSourceSpan _ inner : rest -> freeVarsGuardQualifiers (inner : rest) bodyVars
    GuardExpr condition : rest ->
      Set.union <$> freeVarsExpr condition <*> freeVarsGuardQualifiers rest bodyVars
    GuardPat pat scrutinee : rest -> do
      scrutVars <- freeVarsExpr scrutinee
      patVars <- freeVarsPattern pat
      binders <- patternBinderKeys pat
      restVars <- freeVarsGuardQualifiers rest bodyVars
      pure (scrutVars <> patVars <> Set.difference restVars binders)
    GuardLet decls : rest -> do
      declVars <- freeVarsDecls decls
      localBinders <- declBinderKeys decls
      restVars <- freeVarsGuardQualifiers rest bodyVars
      pure (Set.difference (declVars <> restVars) localBinders)

freeVarsExpr :: Expr -> TcM (Set.Set Entity)
freeVarsExpr expr = do
  vars <- freeVarsExprChildren expr
  foldM (flip insertSyntaxTermKey) vars (mapMaybe nameResolution (exprSyntaxNames expr))

-- | The syntax names of an expression, such as @fromInteger@ for a literal.
exprSyntaxNames :: Expr -> [Name]
exprSyntaxNames expr =
  case expr of
    EInt _ syntax _ _ _ -> literalSyntaxNames syntax
    EFloat _ syntax _ _ _ -> literalSyntaxNames syntax
    ECharHash _ typeName _ _ -> [typeName]
    EString _ conversion _ _ -> maybeToList conversion
    EStringHash _ typeName _ _ -> [typeName]
    EIf _ method _ _ _ -> maybeToList method
    ENegate _ method _ -> [method]
    EStatic _ method _ -> [method]
    EOverloadedLabel _ method _ _ -> [method]
    EArithSeq _ method _ -> maybeToList method
    EGetField _ method _ _ -> [method]
    EGetFieldProjection _ method _ -> [method]
    EList _ syntax method _ -> syntax : maybeToList method
    ETuple _ syntax _ _ -> [syntax]
    _ -> []

freeVarsExprChildren :: Expr -> TcM (Set.Set Entity)
freeVarsExprChildren expr =
  case expr of
    EVar name -> Set.singleton <$> resolvedTermKey name
    ESourceSpan _ inner -> freeVarsExpr inner
    ETc _ inner -> freeVarsExpr inner
    EIf _ _ a b c -> Set.unions <$> mapM freeVarsExpr [a, b, c]
    EMultiWayIf _ alternatives -> Set.unions <$> mapM freeVarsGuardedRhs alternatives
    ELambdaCase _ alts -> Set.unions <$> mapM freeVarsAlt alts
    ELambdaCases _ alts -> Set.unions <$> mapM freeVarsLambdaCaseAlt alts
    EViewPat view inner -> Set.union <$> freeVarsExpr view <*> freeVarsExpr inner
    ELambdaPats _ pats body -> do
      bodyVars <- freeVarsExpr body
      patVars <- Set.unions <$> mapM freeVarsPattern pats
      binders <- Set.unions <$> mapM patternBinderKeys pats
      pure (Set.difference (bodyVars <> patVars) binders)
    EInfix lhs op rhs -> do
      lhsVars <- freeVarsExpr lhs
      rhsVars <- freeVarsExpr rhs
      opKey <- resolvedTermKey op
      pure (Set.insert opKey (lhsVars <> rhsVars))
    ENegate _ _ inner -> freeVarsExpr inner
    EStatic _ _ inner -> freeVarsExpr inner
    ESectionL _ inner op -> do
      innerVars <- freeVarsExpr inner
      opKey <- resolvedTermKey op
      pure (Set.insert opKey innerVars)
    ESectionR _ op inner -> do
      innerVars <- freeVarsExpr inner
      opKey <- resolvedTermKey op
      pure (Set.insert opKey innerVars)
    ELetDecls decls body -> do
      declVars <- freeVarsDecls decls
      bodyVars <- freeVarsExpr body
      localBinders <- declBinderKeys decls
      pure (Set.difference (declVars <> bodyVars) localBinders)
    ECase _ scrut alts -> do
      scrutVars <- freeVarsExpr scrut
      altVars <- Set.unions <$> mapM freeVarsAlt alts
      pure (scrutVars <> altVars)
    ETypeApp inner _ -> freeVarsExpr inner
    ETypeSig inner _ -> freeVarsExpr inner
    EParen inner -> freeVarsExpr inner
    EPragma _ inner -> freeVarsExpr inner
    EList _ _ _ items -> Set.unions <$> mapM freeVarsExpr items
    EArithSeq _ _ arithSeq -> freeVarsArithSeq arithSeq
    ETuple _ _ _ items -> Set.unions <$> mapM (maybe (pure Set.empty) freeVarsExpr) items
    EApp f a -> do
      fVars <- freeVarsExpr f
      aVars <- freeVarsExpr a
      pure (fVars <> aVars)
    EDo _ stmts _ -> freeVarsDoStmts stmts
    EListComp _ body stmts -> freeVarsCompStmts stmts (freeVarsExpr body)
    EListCompParallel _ body branches -> do
      bodyVars <- freeVarsExpr body
      branchVars <- mapM (\stmts -> freeVarsCompStmts stmts (pure Set.empty)) branches
      -- A parallel branch scopes over the body; its binders are removed
      -- from the body variables by the branches that bind them.
      binders <- Set.unions <$> mapM compStmtsBinderKeys branches
      pure (Set.unions branchVars <> Set.difference bodyVars binders)
    ERecordCon name fields _ ->
      Set.insert <$> resolvedTermKey name <*> (Set.unions <$> mapM (freeVarsExpr . recordFieldValue) fields)
    ERecordUpd record fields -> do
      recordVars <- freeVarsExpr record
      fieldVars <- Set.unions <$> mapM (freeVarsExpr . recordFieldValue) fields
      -- A record update names field labels and no head, so nothing else
      -- brings in the record pattern synonym it may rebuild. Its group has
      -- to be checked first for the expansion to find the builder.
      owners <- declaredRecordPatSynOwners (map (nameText . recordFieldName) fields)
      pure (Set.fromList owners <> recordVars <> fieldVars)
    EGetField _ _ record _ -> freeVarsExpr record
    EUnboxedSum _ _ _ inner -> freeVarsExpr inner
    _ -> pure Set.empty

freeVarsLambdaCaseAlt :: LambdaCaseAlt -> TcM (Set.Set Entity)
freeVarsLambdaCaseAlt alt = do
  vars <- freeVarsRhs (lambdaCaseAltRhs alt)
  patVars <- Set.unions <$> mapM freeVarsPattern (lambdaCaseAltPats alt)
  binders <- Set.unions <$> mapM patternBinderKeys (lambdaCaseAltPats alt)
  pure (Set.difference (vars <> patVars) binders)

-- | The free variables of comprehension statements and of the body they
-- scope over. A generator or a let statement binds names for the later
-- statements and the body.
freeVarsCompStmts :: [CompStmt] -> TcM (Set.Set Entity) -> TcM (Set.Set Entity)
freeVarsCompStmts stmts bodyVars =
  case stmts of
    [] -> bodyVars
    CompSourceSpan _ inner : rest -> freeVarsCompStmts (inner : rest) bodyVars
    CompGen _ pat source : rest -> do
      sourceVars <- freeVarsExpr source
      patVars <- freeVarsPattern pat
      binders <- patternBinderKeys pat
      restVars <- freeVarsCompStmts rest bodyVars
      pure (sourceVars <> patVars <> Set.difference restVars binders)
    CompGuard _ condition : rest ->
      Set.union <$> freeVarsExpr condition <*> freeVarsCompStmts rest bodyVars
    CompLetDecls _ decls : rest -> do
      declVars <- freeVarsDecls decls
      binders <- declBinderKeys decls
      restVars <- freeVarsCompStmts rest bodyVars
      pure (Set.difference (declVars <> restVars) binders)
    CompThen _ function : rest ->
      Set.union <$> freeVarsExpr function <*> freeVarsCompStmts rest bodyVars
    CompThenBy _ function key : rest ->
      Set.unions <$> sequence [freeVarsExpr function, freeVarsExpr key, freeVarsCompStmts rest bodyVars]
    CompGroupUsing _ function : rest ->
      Set.union <$> freeVarsExpr function <*> freeVarsCompStmts rest bodyVars
    CompGroupByUsing _ key function : rest ->
      Set.unions <$> sequence [freeVarsExpr key, freeVarsExpr function, freeVarsCompStmts rest bodyVars]

-- | The names that comprehension statements bind.
compStmtsBinderKeys :: [CompStmt] -> TcM (Set.Set Entity)
compStmtsBinderKeys stmts =
  Set.unions <$> mapM binderKeys stmts
  where
    binderKeys stmt =
      case stmt of
        CompSourceSpan _ inner -> compStmtsBinderKeys [inner]
        CompGen _ pat _ -> patternBinderKeys pat
        CompLetDecls _ decls -> declBinderKeys decls
        _ -> pure Set.empty

-- | Add the syntax term that a resolution names, if it names one.
--
-- RebindableSyntax can bind a syntax term such as @>>@ or @negate@ in the
-- same binding group, so the term is a dependency of the binding.
insertSyntaxTermKey :: ResolutionResult -> Set.Set Entity -> TcM (Set.Set Entity)
insertSyntaxTermKey result vars =
  case result of
    ResolutionOk resolution
      | resolutionNamespace resolution == ResolutionNamespaceTerm,
        IdentifierNamed methodName <- resolutionIdentifier resolution -> do
          methodKey <- resolvedTargetTermKey methodName (resolutionTarget resolution)
          pure (Set.insert methodKey vars)
    _ -> pure vars

-- | The free variables of statements. The method names of a statement
-- are syntax terms, and they are free variables of the statement.
freeVarsDoStmts :: [DoStmt Expr] -> TcM (Set.Set Entity)
freeVarsDoStmts stmts =
  case stmts of
    [] -> pure Set.empty
    stmt : rest -> do
      vars <- freeVarsDoStmtsChildren stmt rest
      foldM (flip insertSyntaxTermKey) vars (mapMaybe nameResolution (doStmtMethodNames stmt))

-- | The method names of a statement, under its wrappers.
doStmtMethodNames :: DoStmt body -> [Name]
doStmtMethodNames stmt =
  case peelDoStmtSourceSpan stmt of
    DoBind methods _ _ -> foldMap doBindMethodsNames methods
    DoExpr method _ -> maybeToList method
    DoRecStmt _ methods _ -> foldMap doRecMethodsNames methods
    _ -> []

freeVarsDoStmtsChildren :: DoStmt Expr -> [DoStmt Expr] -> TcM (Set.Set Entity)
freeVarsDoStmtsChildren stmt rest =
  case stmt of
    DoSourceSpan _ inner -> freeVarsDoStmtsChildren inner rest
    DoRecKnot _ inner -> freeVarsDoStmtsChildren inner rest
    DoExpr _ body -> Set.union <$> freeVarsExpr body <*> freeVarsDoStmts rest
    DoBind _ pat body -> do
      bodyVars <- freeVarsExpr body
      patVars <- freeVarsPattern pat
      restVars <- freeVarsDoStmts rest
      binders <- patternBinderKeys pat
      pure (bodyVars <> patVars <> Set.difference restVars binders)
    DoLetDecls decls -> do
      declVars <- freeVarsDecls decls
      restVars <- freeVarsDoStmts rest
      binders <- declBinderKeys decls
      pure (Set.difference (declVars <> restVars) binders)
    -- The variables of a recursive group are in scope in all of its
    -- statements and in the statements after it.
    DoRecStmt _ _ inner -> do
      innerVars <- freeVarsDoStmts inner
      restVars <- freeVarsDoStmts rest
      binders <- Set.fromList <$> mapM resolvedUnqualifiedTermKey (recStmtBinderNames inner)
      pure (Set.difference (innerVars <> restVars) binders)

-- | The free variables of an arithmetic sequence. The enumeration method is
-- a syntax term, and it is a free variable of the sequence.
freeVarsArithSeq :: ArithSeq -> TcM (Set.Set Entity)
freeVarsArithSeq arithSeq = do
  vars <- freeVarsArithSeqItems arithSeq
  foldM (flip insertSyntaxTermKey) vars (mapMaybe nameResolution (maybeToList (arithSeqMethod arithSeq)))

freeVarsArithSeqItems :: ArithSeq -> TcM (Set.Set Entity)
freeVarsArithSeqItems arithSeq =
  case arithSeq of
    ArithSeqSourceSpan _ inner -> freeVarsArithSeqItems inner
    ArithSeqFrom _ from -> freeVarsExpr from
    ArithSeqFromThen _ from thenExpr -> Set.union <$> freeVarsExpr from <*> freeVarsExpr thenExpr
    ArithSeqFromTo _ from to -> Set.union <$> freeVarsExpr from <*> freeVarsExpr to
    ArithSeqFromThenTo _ from thenExpr to -> Set.unions <$> mapM freeVarsExpr [from, thenExpr, to]

freeVarsAlt :: CaseAlt Expr -> TcM (Set.Set Entity)
freeVarsAlt (CaseAlt _ pat rhs) = do
  vars <- freeVarsRhs rhs
  patVars <- freeVarsPattern pat
  binders <- patternBinderKeys pat
  pure (Set.difference (vars <> patVars) binders)

declBinderKeys :: [Decl] -> TcM (Set.Set Entity)
declBinderKeys decls =
  Set.unions <$> mapM declBinderKeySet decls

declBinderKeySet :: Decl -> TcM (Set.Set Entity)
declBinderKeySet decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name _) -> Set.singleton <$> resolvedUnqualifiedTermKey name
    DeclValue (PatternBind _ pat _) -> patternBinderKeys pat
    _ -> pure Set.empty

patternBinderKeys :: Pattern -> TcM (Set.Set Entity)
patternBinderKeys pat = Set.fromList <$> mapM resolvedUnqualifiedTermKey (patternBinderNames pat)

patternBinderKeyList :: Pattern -> TcM [Entity]
patternBinderKeyList = mapM resolvedLocalTermKey . patternBinderNames

hasPartialTypeSig :: Decl -> Bool
hasPartialTypeSig decl =
  case peelDeclSourceSpan decl of
    DeclTypeSig _ ty -> hasWildcardType ty
    _ -> False

-- | The uniques of the type variables of a type that no forall of the type
-- binds.
typeFreeTyVars :: TcType -> Set.Set Unique
typeFreeTyVars ty =
  case ty of
    TcTyVar tyVar -> Set.insert (tvUnique tyVar) (typeFreeTyVars (tvKind tyVar))
    TcMetaTv {} -> Set.empty
    TcArrowTy -> Set.empty
    TcTyLit {} -> Set.empty
    TcKindedTyCon _ kindArguments -> Set.unions (map typeFreeTyVars kindArguments)
    TcTyConApp _ kindArguments arguments -> Set.unions (map typeFreeTyVars (kindArguments <> arguments))
    TcFunTy argument result -> typeFreeTyVars argument <> typeFreeTyVars result
    TcForAllTy tyVar body -> Set.delete (tvUnique tyVar) (typeFreeTyVars body)
    TcQualTy predicates body -> Set.unions (typeFreeTyVars body : map predFreeTyVars predicates)
    TcAppTy function argument -> typeFreeTyVars function <> typeFreeTyVars argument

-- | The uniques of the type variables of a predicate that no quantifier of
-- the predicate binds.
predFreeTyVars :: Pred -> Set.Set Unique
predFreeTyVars predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> Set.unions (map typeFreeTyVars (classKindArguments <> arguments))
    EqPred left right -> typeFreeTyVars left <> typeFreeTyVars right
    IParamPred _ payload -> typeFreeTyVars payload
    IrredPred constraint -> typeFreeTyVars constraint
    QuantifiedPred variables antecedents consequent ->
      foldr
        (Set.delete . tvUnique)
        (Set.unions (predFreeTyVars consequent : map predFreeTyVars antecedents))
        variables
