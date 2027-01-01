-- | The annotations of the local bindings, and the placeholders of their
-- types.
module Aihc.Tc.Generate.Bind.Annotate
  ( annotateRecursiveOccurrences,
    annotateRecursiveTermOccurrences,
    annotateLocalBindingDecls,
    binderType,
    placeholderFor,
    withLocalPlaceholders,
    withLocalBinders,
    withReboundLocalBinders,
    tiePlaceholder,
    tiePatternPlaceholder,
  )
where

import Aihc.Resolve (ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotated (..), TcAnnotation (..), pendingAnnotation)
import Aihc.Tc.Constraint
import Aihc.Tc.Evidence (EvTerm (..))
import Aihc.Tc.Generate.Bind.FreeVars (patternBinderKeyList, valueDeclBinderKeys)
import Aihc.Tc.Generate.Bind.Group (localSchemeBinder, patternIsStrict)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( Decl (..),
    Expr (..),
    Name (..),
    Pattern (..),
    PatternTc (..),
    UnqualifiedName (..),
    ValueDecl (..),
    addNameTc,
    knownSourceSpan,
    nameResolved,
    unqualifiedNameText,
  )
import Aihc.Tc.Syntax.Binders (patternBinderName)
import Aihc.Tc.Syntax.Traverse (Walk (..), Walkable, idWalk, walk)
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkType)
import Control.Monad ((<=<))
import Data.Either (isRight)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set qualified as Set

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
      eqCt <- newWanted (LetOrigin Nothing) Nothing (EqPred placeholderTy ty)
      pure (cts ++ [eqCt])

tiePatternPlaceholder :: Map Entity TcType -> [Ct] -> (UnqualifiedName, TcType) -> TcM [Ct]
tiePatternPlaceholder placeholders cts (name, ty) = do
  key <- resolvedLocalTermKey name
  tiePlaceholder placeholders key ty cts
