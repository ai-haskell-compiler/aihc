-- | The groups of the local declarations: their signatures, their clauses,
-- and their dependencies.
module Aihc.Tc.Generate.Bind.Group
  ( localSchemeBinders,
    localSchemeBinder,
    localSigToScheme,
    reachableKindMetas,
    localDeclComponents,
    isImplicitParamDecl,
    distinctLocalBinders,
    monomorphicBinder,
    restrictedBinderKeys,
    ScopedSigs,
    shouldGeneralizeLocal,
    patternIsStrict,
    DeclGroup (..),
    renderGroup,
    groupValueDecls,
    groupBinders,
    replaceFunctionDeclMatches,
    collectRawSigs,
  )
where

import Aihc.Tc.Condition (allM)
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Bind.FreeVars (declTermReferences, declaredBinderKeys, freeVarsDecls, patternBinderKeyList)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Kind (deferKindMetas, hasWildcardType, sigToScheme, zonkKind)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeMetasOfKinds)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( Decl (..),
    ForallTelescope (..),
    Match (..),
    Pattern (..),
    TyVarBinder (..),
    Type (..),
    UnqualifiedName (..),
    ValueDecl (..),
    peelDeclSourceSpan,
    unqualifiedNameText,
  )
import Aihc.Tc.Syntax.Traverse (Collect, Walk (..), collected, idWalk, runCollect, walk)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (defaultPartialSchemeKinds, defaultTypeSchemeKinds, zonkPred, zonkType)
import Control.Monad (filterM, foldM)
import Data.Graph qualified as Graph
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)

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

isImplicitParamDecl :: Decl -> Bool
isImplicitParamDecl decl =
  case peelDeclSourceSpan decl of
    DeclImplicitParam {} -> True
    _ -> False

distinctLocalBinders :: [UnqualifiedName] -> TcM [UnqualifiedName]
distinctLocalBinders = fmap snd . foldM addBinder (Set.empty, [])
  where
    addBinder (keys, binders) binder = do
      key <- resolvedLocalTermKey binder
      if Set.member key keys
        then pure (keys, binders)
        else pure (Set.insert key keys, binders <> [binder])

monomorphicBinder :: Map Entity TypeScheme -> Map Entity TcType -> UnqualifiedName -> TcM (UnqualifiedName, TcBinder)
monomorphicBinder sigs placeholders name =
  do
    key <- resolvedLocalTermKey name
    case Map.lookup key sigs of
      Just scheme -> pure (name, localSchemeBinder scheme)
      Nothing -> do
        ty <- maybe freshMetaTv zonkType (Map.lookup key placeholders)
        pure (name, TcMonoIdBinder ty)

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

-- | The type variables that the signatures of a local group scope over
-- their bindings, by binder.
type ScopedSigs = Map Entity (Map Text (TyVarId, TcType))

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

hasPartialTypeSig :: Decl -> Bool
hasPartialTypeSig decl =
  case peelDeclSourceSpan decl of
    DeclTypeSig _ ty -> hasWildcardType ty
    _ -> False
