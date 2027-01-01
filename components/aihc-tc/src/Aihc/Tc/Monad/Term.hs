{-# LANGUAGE OverloadedStrings #-}

-- | The types of the terms that are in scope.
module Aihc.Tc.Monad.Term
  ( lookupResolvedTerm,
    lookupTermKey,
    lookupTermPackages,
    resolvedTermKey,
    resolvedTargetTermKey,
    resolvedUnqualifiedTermKey,
    withVisibleTerms,
    isTermVisible,
    extendTermEnv,
    withRecBinders,
    recordRecKnotOccurrence,
    takeRecKnotOccurrences,
    rebindTermEnv,
    extendResolvedTermEnv,
    extendTermKeyEnvPermanent,
    replaceTermKeyEnvPermanent,
    finalizeInferredTermEnvPermanent,
    extendTyConTermEnvPermanent,
    extendResolvedTermEnvPermanent,
    resolvedTermTarget,
    resolvedLocalTermKey,
    binderResolutionIn,
  )
where

import Aihc.Resolve (PackageId (..), ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotation)
import Aihc.Tc.Interface (termKeysNamed, factEnvTerm, factEnvTermPackages)
import Aihc.Tc.Monad.Meta (getTcLevel, promoteTypes)
import Aihc.Tc.Monad.State
  ( Closedness (..),
    TcBinder (..),
    TcDeclarations (..),
    TcEnv (..),
    TcM (..),
    abortTc,
    asks,
    getsDeclarations,
    insertNewMap,
    local,
    modifyDeclarations,
  )
import Aihc.Tc.Syntax (Name (..), UnqualifiedName (..), binderResolved, nameText, termResolved, unqualifiedNameText)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)

lookupResolvedTerm :: Text -> Entity -> TcM (Maybe TcBinder)
lookupResolvedTerm displayName resolved =
  resolvedNameTermKey displayName resolved >>= lookupTermKey

lookupTermKey :: Entity -> TcM (Maybe TcBinder)
lookupTermKey key =
  case key of
    EntityLocal _ ->
      asks $ \env -> Map.lookup key (tcEnvTerms env)
    EntityGlobal {} ->
      getsDeclarations $ \s ->
        case Map.lookup key (tcsGlobalTerms s) of
          Just binder -> Just binder
          Nothing -> (`TcIdBinder` Closed) <$> factEnvTerm key (tcsFacts s)
    EntitySyntax -> pure Nothing

-- | The packages whose module of the given name defines a term of the
-- given name, in the current group and in the facts.
lookupTermPackages :: Text -> Text -> TcM [PackageId]
lookupTermPackages moduleName' name =
  getsDeclarations $ \s ->
    [ package
    | EntityGlobal (GlobalName _ package termModule _) <- termKeysNamed name (tcsGlobalTerms s),
      termModule == moduleName'
    ]
      <> factEnvTermPackages moduleName' name (tcsFacts s)

resolvedTermKey :: Name -> TcM Entity
resolvedTermKey name =
  resolvedTargetTermKey (nameText name) =<< resolvedTermTarget name

resolvedTargetTermKey :: Text -> Entity -> TcM Entity
resolvedTargetTermKey = resolvedNameTermKey

resolvedUnqualifiedTermKey :: UnqualifiedName -> TcM Entity
resolvedUnqualifiedTermKey name =
  case termResolution name of
    Just resolution ->
      resolvedNameTermKey (unqualifiedNameText name) (resolutionTarget resolution)
    Nothing ->
      abortTc ("missing resolver annotation for binder " <> show (unqualifiedNameText name))

resolvedNameTermKey :: Text -> Entity -> TcM Entity
resolvedNameTermKey displayName resolved =
  case resolved of
    EntityLocal {} -> pure resolved
    EntityGlobal {} -> pure resolved
    EntitySyntax ->
      abortTc ("built-in syntax has no term key: " <> show displayName)

-- | Use the resolver's scope facts without another name resolution pass.
withVisibleTerms :: [Entity] -> TcM a -> TcM a
withVisibleTerms terms = local (\env -> env {tcEnvVisibleTerms = Set.fromList terms})

isTermVisible :: Entity -> TcM Bool
isTermVisible key = asks (Set.member key . tcEnvVisibleTerms)

-- | Extend the term environment with a new binding for the duration
-- of the given computation.
extendTermEnv :: Entity -> TcBinder -> TcM a -> TcM a
extendTermEnv key binder action = do
  promoteBinder binder
  terms <- asks tcEnvTerms
  recBinders <- asks tcEnvRecBinders
  terms' <-
    if Set.member key recBinders
      then pure (Map.insert key binder terms)
      else insertNewMap "local term environment" key binder terms
  local (\env -> env {tcEnvTerms = terms', tcEnvRecBinders = Set.delete key recBinders}) action

-- | Bind the variables of a recursive @do@ group to their knot types. A
-- statement of the group can then bind each variable again.
withRecBinders :: [(Entity, TcType)] -> TcM a -> TcM a
withRecBinders binders action = do
  mapM_ (promoteBinder . TcMonoIdBinder . snd) binders
  terms <- asks tcEnvTerms
  terms' <- foldM (\acc (key, ty) -> insertNewMap "local term environment" key (TcMonoIdBinder ty) acc) terms binders
  local
    ( \env ->
        env
          { tcEnvTerms = terms',
            tcEnvRecBinders = Set.union (Set.fromList (map fst binders)) (tcEnvRecBinders env)
          }
    )
    action

-- | Record the occurrence annotation of a generalized group variable at
-- the knot of its recursive @do@ group.
recordRecKnotOccurrence :: Entity -> TcAnnotation -> TcM ()
recordRecKnotOccurrence key annotation =
  modifyDeclarations (\s -> s {tcsRecKnotOccurrences = Map.insert key annotation (tcsRecKnotOccurrences s)})

-- | Take the knot occurrence annotations of the given group variables.
takeRecKnotOccurrences :: [Entity] -> TcM [(Entity, TcAnnotation)]
takeRecKnotOccurrences keys = do
  occurrences <- getsDeclarations tcsRecKnotOccurrences
  modifyDeclarations (\s -> s {tcsRecKnotOccurrences = foldr Map.delete (tcsRecKnotOccurrences s) keys})
  pure [(key, annotation) | key <- keys, Just annotation <- [Map.lookup key occurrences]]

rebindTermEnv :: Entity -> TcBinder -> TcM a -> TcM a
rebindTermEnv key binder action = do
  promoteBinder binder
  local (\env -> env {tcEnvTerms = Map.insert key binder (tcEnvTerms env)}) action

-- | Move the open meta-variables of a monomorphic binder type to the level
-- of the current scope, which is the scope of the binder. The type can come
-- from an expression with deeper scopes. In @case \_ -> \_ -> mempty of v
-- -> let g _ = v () () in g ()@, the type of @mempty@ belongs to the
-- second lambda. Without this step, @g@ would quantify it, although the
-- type of @v@ mentions it.
promoteBinder :: TcBinder -> TcM ()
promoteBinder binder =
  case binder of
    TcMonoIdBinder ty -> do
      level <- getTcLevel
      promoteTypes level [ty]
    TcIdBinder {} -> pure ()

extendResolvedTermEnv :: UnqualifiedName -> TcBinder -> TcM a -> TcM a
extendResolvedTermEnv name binder action = do
  key <- resolvedLocalTermKey name
  extendTermEnv key binder action

-- | Permanently extend the global term environment (for top-level
-- declarations like data constructors and top-level bindings).
extendTermKeyEnvPermanent :: Entity -> TcBinder -> TcM ()
extendTermKeyEnvPermanent key binder = do
  terms <- getsDeclarations tcsGlobalTerms
  terms' <- insertNewMap "global term environment" key binder terms
  modifyDeclarations $ \state -> state {tcsGlobalTerms = terms'}

-- | Replace a permanent global term entry. A synthesized binding registers
-- a provisional type before its check and the checked type after it.
replaceTermKeyEnvPermanent :: Entity -> TcBinder -> TcM ()
replaceTermKeyEnvPermanent key binder = do
  modifyDeclarations $ \state -> state {tcsGlobalTerms = Map.insert key binder (tcsGlobalTerms state)}

-- | Replace the temporary monomorphic entries for one inferred top-level
-- binding. No other permanent term entry can use this operation.
finalizeInferredTermEnvPermanent :: Entity -> TcType -> TypeScheme -> TcM ()
finalizeInferredTermEnvPermanent key placeholderTy scheme = do
  terms <- getsDeclarations tcsGlobalTerms
  terms' <- finalizePlaceholder terms key
  modifyDeclarations $ \state -> state {tcsGlobalTerms = terms'}
  where
    finalizedBinder = TcIdBinder scheme Closed
    finalizePlaceholder entries placeholderKey =
      case Map.lookup placeholderKey entries of
        Just (TcMonoIdBinder existingTy)
          | existingTy == placeholderTy ->
              pure (Map.insert placeholderKey finalizedBinder entries)
        Just _ ->
          abortTc ("global term key is not the expected inferred placeholder: " <> show placeholderKey)
        Nothing ->
          abortTc ("missing inferred term placeholder key: " <> show placeholderKey)

extendTyConTermEnvPermanent :: TyCon -> Text -> TcBinder -> TcM ()
extendTyConTermEnvPermanent tyCon name =
  extendTermKeyEnvPermanent (tyConMemberTermKey tyCon name)

-- | Add a source binder under its resolver identity.
extendResolvedTermEnvPermanent :: UnqualifiedName -> TcBinder -> TcM ()
extendResolvedTermEnvPermanent name binder = do
  key <- resolvedUnqualifiedTermKey name
  extendTermKeyEnvPermanent key binder

resolvedTermTarget :: Name -> TcM Entity
resolvedTermTarget name =
  case termResolved name of
    Just resolution -> pure (resolutionTarget resolution)
    Nothing ->
      abortTc ("missing resolver annotation for term occurrence " <> show (nameText name))

resolvedLocalTermKey :: UnqualifiedName -> TcM Entity
resolvedLocalTermKey name =
  case termResolution name of
    Just resolution ->
      case resolutionTarget resolution of
        localKey@EntityLocal {} -> pure localKey
        target ->
          abortTc ("expected local resolver annotation for binder " <> show (unqualifiedNameText name) <> ", got " <> show target)
    Nothing ->
      abortTc ("missing resolver annotation for binder " <> show (unqualifiedNameText name))

-- | The term resolution of a binder.
termResolution :: UnqualifiedName -> Maybe Resolved
termResolution = binderResolutionIn (== ResolutionNamespaceTerm)

-- | The resolution of a binder, when its namespace is a wanted one.
binderResolutionIn :: (ResolutionNamespace -> Bool) -> UnqualifiedName -> Maybe Resolved
binderResolutionIn wanted name =
  case binderResolved name of
    Just resolution | wanted (resolutionNamespace resolution) -> Just resolution
    _ -> Nothing
