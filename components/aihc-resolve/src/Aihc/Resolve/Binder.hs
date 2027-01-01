{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The binders of declarations and patterns, and the errors of wrong
-- binders.
module Aihc.Resolve.Binder
  ( punnedField,
    mixedImplicitParamErrors,
    duplicateValueErrors,
    declSignatureScope,
    bindLeftToRight,
    bindPatternVariable,
    resolveWildcardField,
    bindRecordWildcardFields,
    wildcardFieldNames,
    allocateLocalDeclBinders,
    declBinderCandidates,
    declBinderCandidate,
    topLevelTermDefinition,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Monad
import Aihc.Resolve.Name (TermDefinition, resolveUnqualifiedNameTo)
import Aihc.Resolve.Scope
import Aihc.Resolve.Span
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Data.List (find)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (mapAccumM)

-- | A field of a record wildcard, as a pun.
punnedField :: Text -> a -> R.RecordField a
punnedField fieldName value =
  R.RecordField
    { R.recordFieldName = R.mkName Nothing NameVarId fieldName,
      R.recordFieldValue = value,
      R.recordFieldPun = True
    }

-- | The error of each implicit-parameter binding in a group that also has
-- other declarations, in the order of the declarations.
--
-- GHC does not permit a @let@ or @where@ group with both kinds of binding.
mixedImplicitParamErrors :: [Decl] -> ResolveM [Maybe ResolveError]
mixedImplicitParamErrors decls
  | any isImplicitParamDecl decls && not (all isImplicitParamDecl decls) = mapM mark decls
  | otherwise = pure (map (const Nothing) decls)
  where
    isImplicitParamDecl decl =
      case snd (peelDeclSpan decl) of
        DeclImplicitParam {} -> True
        _ -> False
    mark decl =
      case peelDeclSpan decl of
        (declSpan, DeclImplicitParam name _ _) -> do
          ambient <- currentSpan
          Just
            <$> resolveFailure
              (spanStartNameSpan (declSpan <|> ambient) name)
              (IdentifierNamed name)
              ResolutionNamespaceTerm
              "implicit-parameter binding in a group with other bindings"
        _ -> pure Nothing

-- | The error of each value binding that defines a name again, in the
-- order of the declarations.
--
-- The parser gives each equation of a function as one binding. The
-- adjacent equations of a function with arguments are one definition.
-- Other bindings of one group that define the same name are two
-- definitions. GHC does not permit this. The field scope gives the record
-- fields that a pattern binding can pun.
duplicateValueErrors :: Scope -> [Decl] -> ResolveM [Maybe ResolveError]
duplicateValueErrors fieldScope decls
  -- Almost no group has a repeated name.
  | not (repeatsName Set.empty Nothing decls) = pure (Nothing <$ decls)
  | otherwise = traverse (traverse duplicateError) (repeatedBinders Set.empty Nothing decls)
  where
    -- Whether 'repeatedBinders' finds a name. Most bindings are functions.
    repeatsName _ _ [] = False
    -- The first declaration of a group repeats no name. Many local groups
    -- have only one declaration.
    repeatsName defined _ [_] | Set.null defined = False
    repeatsName defined previous (decl : rest) =
      case snd (peelDeclSpan decl) of
        DeclValue value@(FunctionBind name _)
          | isJust equation && equation == previous -> repeatsName defined previous rest
          | otherwise -> Set.member key defined || repeatsName (Set.insert key defined) equation rest
          where
            !equation = functionEquation value
            !key = unqualifiedNameOccurrence name
        DeclValue _ ->
          let names = map (unqualifiedNameOccurrence . snd) (declBinderCandidates fieldScope decl)
           in any (`Set.member` defined) names || repeatsName (List.foldl' (flip Set.insert) defined names) Nothing rest
        _ -> repeatsName defined Nothing rest
    -- The first binder of each declaration that repeats a name.
    repeatedBinders _ _ [] = []
    repeatedBinders defined previous (decl : rest) =
      case snd (peelDeclSpan decl) of
        DeclValue value
          | isJust equation && equation == previous -> Nothing : repeatedBinders defined equation rest
          | otherwise -> find (\(_, name) -> unqualifiedNameOccurrence name `Set.member` defined) binders : repeatedBinders defined' equation rest
          where
            equation = functionEquation value
            binders = declBinderCandidates fieldScope decl
            !defined' = List.foldl' (\acc (_, name) -> Set.insert (unqualifiedNameOccurrence name) acc) defined binders
        _ -> Nothing : repeatedBinders defined Nothing rest
    duplicateError (span', name) = do
      ambient <- currentSpan
      resolveFailure
        (span' <|> ambient)
        (IdentifierNamed (unqualifiedNameOccurrence name))
        ResolutionNamespaceTerm
        "duplicate definition of a value"
    -- The name of an equation that the next equation can continue. An
    -- equation without arguments is a full definition, as in GHC.
    functionEquation value =
      case value of
        FunctionBind name matches
          | not (null matches),
            all (not . null . matchPats) matches ->
              Just (unqualifiedNameOccurrence name)
        _ -> Nothing

declSignatureScope :: Decl -> Map.Map Text Binders -> Maybe Binders
declSignatureScope decl signatureScopes =
  case declBinderCandidate decl of
    Just (_, name) -> Map.lookup (unqualifiedNameOccurrence name) signatureScopes
    Nothing -> Nothing

-- | Bind the elements of a structure left to right. Each element sees the
-- variables that the elements before it bind. The result is the union of
-- all the bound variables.
bindLeftToRight :: (Traversable t) => (a -> ResolveM (Binders, b)) -> t a -> ResolveM (Binders, t b)
bindLeftToRight bind = mapAccumM step noBinders
  where
    step bound item = do
      (scope, item') <- extendBinders bound (bind item)
      -- Most binding structures have one element or bind few variables.
      pure (if isNoBinders bound then scope else scope `joinBinders` bound, item')

-- | Bind a variable of a pattern, and give a warning if it shadows a name.
bindPatternVariable :: Maybe SourceSpan -> UnqualifiedName -> ResolveM (Binders, R.UnqualifiedName)
bindPatternVariable sp name = do
  entity <- freshLocal
  let key = unqualifiedNameOccurrence name
  warnShadowing (knownSourceSpan (unqualifiedNameSourceSpan name) <|> sp) key
  name' <- resolveUnqualifiedNameTo sp ResolutionNamespaceTerm (Found entity) name
  pure (termBinder key entity, name')

-- | A record wildcard in a pattern binds each remaining field to a variable
-- with the field name. The pattern lists these fields as puns, so a later
-- phase sees an ordinary record pattern. The first argument is the
-- constructor, and the second argument resolves the variable.
resolveWildcardField :: R.Name -> (Maybe SourceSpan -> UnqualifiedName -> ResolveM R.UnqualifiedName) -> Text -> ResolveM (R.RecordField R.Pattern)
resolveWildcardField conName resolveVariable fieldName = do
  ambient <- currentSpan
  let sp = knownSourceSpan (R.nameSourceSpan conName) <|> ambient
  punnedField fieldName . R.PVar
    <$> resolveVariable sp (mkUnqualifiedName NameVarId fieldName) {unqualifiedNameSourceSpan = fromMaybe noSourceSpan sp}

bindRecordWildcardFields :: Name -> [RecordField Pattern] -> Bool -> ResolveM [(Text, Entity)]
bindRecordWildcardFields conName fields wildcard =
  mapM bindField =<< wildcardFieldNames conName fields wildcard
  where
    bindField fieldName = do
      entity <- freshLocal
      pure (fieldName, entity)

-- | The field names that a record wildcard binds, taken from the
-- constructor in the current scope.
wildcardFieldNames :: Name -> [RecordField Pattern] -> Bool -> ResolveM [Text]
wildcardFieldNames conName fields wildcard = do
  scope <- currentScope
  pure (recordWildcardFieldNames scope conName fields wildcard)

allocateLocalDeclBinders :: [Decl] -> ResolveM (Map.Map Text Entity, Binders)
allocateLocalDeclBinders decls = do
  fieldScope <- currentScope
  -- A signature names a binder of the group. Only a binding gives a
  -- warning, at the binder.
  mapM_
    (\(span', name) -> warnShadowing span' (unqualifiedNameOccurrence name))
    (concatMap (declBinderCandidates fieldScope) (filter isValueDecl decls))
  (targets, scope) <- foldM (step fieldScope) (Map.empty, noBinders) decls
  -- A local binder hides the fixity of an outer operator with the same
  -- name. Thus, each local binder gets its local fixity or the default.
  let declared = Map.unions (map localDeclFixities decls)
      fixities = Map.union declared (Map.map (const defaultOperatorFixity) targets)
  pure (targets, scope {binderFixities = Map.restrictKeys fixities (Map.keysSet targets)})
  where
    isValueDecl decl =
      case snd (peelDeclSpan decl) of
        DeclValue _ -> True
        _ -> False
    step fieldScope acc decl = foldM addBinder acc (declBinderCandidates fieldScope decl)
    addBinder (targets, scope) (_, name) = do
      entity <- freshLocal
      let key = unqualifiedNameOccurrence name
      pure (Map.insert key entity targets, bindTerm key entity scope)

-- | The term operator fixities that a local declaration group declares.
localDeclFixities :: Decl -> Map.Map Text OperatorFixity
localDeclFixities decl =
  case snd (peelDeclSpan decl) of
    DeclFixity assoc mNamespace mPrec ops
      | mNamespace /= Just IEEntityNamespaceType ->
          Map.fromList [(unqualifiedNameOccurrence op, OperatorFixity assoc (fromMaybe 9 mPrec)) | op <- ops]
    _ -> Map.empty

-- | Collect all term binders introduced by a declaration (handles tuple patterns etc.)
declBinderCandidates :: Scope -> Decl -> [(Maybe SourceSpan, UnqualifiedName)]
declBinderCandidates fieldScope decl =
  let (outerSp, innerDecl) = peelDeclSpan decl
   in case innerDecl of
        DeclValue valueDecl ->
          case valueDecl of
            FunctionBind name _ ->
              let loc = outerSp
               in [(spanStartNameSpan loc (unqualifiedNameOccurrence name), name)]
            PatternBind _ pat _ ->
              let loc = peelPatternSpan pat <|> outerSp
               in collectPatVarBinders fieldScope loc pat
        DeclTypeSig [name] _ ->
          [(spanStartNameSpan outerSp (unqualifiedNameOccurrence name), name)]
        _ -> []

declBinderCandidate :: Decl -> Maybe (Maybe SourceSpan, UnqualifiedName)
declBinderCandidate decl =
  let (outerSp, innerDecl) = peelDeclSpan decl
   in case innerDecl of
        DeclValue valueDecl ->
          case valueDecl of
            FunctionBind name _ ->
              let loc = outerSp
               in Just (spanStartNameSpan loc (unqualifiedNameOccurrence name), name)
            PatternBind _ pat _ ->
              case peelPatternSourceSpan pat of
                PVar name ->
                  let loc =
                        peelPatternSpan pat <|> outerSp
                   in Just (spanStartNameSpan loc (unqualifiedNameOccurrence name), name)
                _ -> Nothing
        DeclTypeSig [name] _ ->
          Just (spanStartNameSpan outerSp (unqualifiedNameOccurrence name), name)
        _ -> Nothing

topLevelTermDefinition :: Scope -> TermDefinition
topLevelTermDefinition scope name =
  Just (lookupTermDefinition (unqualifiedNameOccurrence name) scope)
