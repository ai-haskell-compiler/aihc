{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | A walk of the syntax tree that knows the local variables in scope, and
-- the rule by which a unique name of a splice captures a plain name.
--
-- The walk does not know the fields that a record wildcard @{..}@ binds,
-- and an @mdo@ block is in scope only below each statement.
module Aihc.Th.Scope
  ( ScopeWalk (..),
    walkScope,
    declBinders,
    valueBinders,
    patternBinders,
    uniqueOccurrence,
    bindOccurrences,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Syntax
import Aihc.Th.Walk (gmapM)
import Data.Char (isDigit)
import Data.Data (Data)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT, (:~:) (Refl))

-- | What a walk does with a scope and with a node.
data ScopeWalk m scope = ScopeWalk
  { -- | Add the variables of one group of binders to the scope.
    walkBind :: [Text] -> scope -> scope,
    -- | Change a node. The walk goes into the parts of a node only when
    -- the result is 'Nothing'.
    walkNode :: forall value. (Data value) => scope -> value -> Maybe (m value)
  }

-- | Walk a syntax tree with the local variables in scope.
walkScope :: forall m scope syntax. (Monad m) => ScopeWalk m scope -> (Data syntax) => scope -> syntax -> m syntax
walkScope walk = go
  where
    bind = walkBind walk

    go :: forall value. (Data value) => scope -> value -> m value
    go scope value =
      case walkNode walk scope value of
        Just changed -> changed
        Nothing
          | Just Refl <- eqT @value @Expr -> expression scope value
          | Just Refl <- eqT @value @Match -> do
              patterns <- mapM (go scope) (matchPats value)
              rhs <- go (bind (concatMap patternBinders (matchPats value)) scope) (matchRhs value)
              pure value {matchPats = patterns, matchRhs = rhs}
          | Just Refl <- eqT @value @(Rhs Expr) -> rightSide scope value
          | Just Refl <- eqT @value @(CaseAlt Expr) -> do
              pat <- go scope (caseAltPattern value)
              rhs <- go (bind (patternBinders (caseAltPattern value)) scope) (caseAltRhs value)
              pure value {caseAltPattern = pat, caseAltRhs = rhs}
          | Just Refl <- eqT @value @LambdaCaseAlt -> do
              patterns <- mapM (go scope) (lambdaCaseAltPats value)
              rhs <- go (bind (concatMap patternBinders (lambdaCaseAltPats value)) scope) (lambdaCaseAltRhs value)
              pure value {lambdaCaseAltPats = patterns, lambdaCaseAltRhs = rhs}
          | Just Refl <- eqT @value @(GuardedRhs Expr) -> do
              -- Each guard is in scope in the guards after it and in the
              -- body.
              (guards, scope') <- inSequence guard scope (guardedRhsGuards value)
              body <- go scope' (guardedRhsBody value)
              pure value {guardedRhsGuards = guards, guardedRhsBody = body}
          | otherwise -> gmapM (go scope) value

    expression scope expr =
      case expr of
        ELambdaPats patterns body ->
          ELambdaPats <$> mapM (go scope) patterns <*> go (bind (concatMap patternBinders patterns) scope) body
        ELetDecls decls body -> do
          let scope' = bind (declBinders decls) scope
          ELetDecls <$> mapM (go scope') decls <*> go scope' body
        EDo statements flavor -> do
          (statements', _) <- inSequence statement scope statements
          pure (EDo statements' flavor)
        EListComp body statements -> do
          (statements', scope') <- inSequence compStatement scope statements
          body' <- go scope' body
          pure (EListComp body' statements')
        EListCompParallel body branches -> do
          branches' <- mapM (fmap fst . inSequence compStatement scope) branches
          body' <- go (bind (concatMap (concatMap compBinders) branches) scope) body
          pure (EListCompParallel body' branches')
        EProc pat command ->
          EProc <$> go scope pat <*> go (bind (patternBinders pat) scope) command
        _ -> gmapM (go scope) expr

    -- A @where@ clause is in scope in the guards and in the bodies.
    rightSide scope rhs =
      case rhs of
        UnguardedRhs ann body decls -> do
          let scope' = whereScope decls
          decls' <- mapM (mapM (go scope')) decls
          body' <- go scope' body
          pure (UnguardedRhs ann body' decls')
        GuardedRhss ann guarded decls -> do
          let scope' = whereScope decls
          decls' <- mapM (mapM (go scope')) decls
          guarded' <- mapM (go scope') guarded
          pure (GuardedRhss ann guarded' decls')
      where
        whereScope = maybe scope (\decls -> bind (declBinders decls) scope)

    -- Each item is in scope in the items after it.
    inSequence :: (scope -> item -> m (item, scope)) -> scope -> [item] -> m ([item], scope)
    inSequence _ scope [] = pure ([], scope)
    inSequence step scope (item : rest) = do
      (item', scope') <- step scope item
      (rest', final) <- inSequence step scope' rest
      pure (item' : rest', final)

    -- The source of a pattern does not see the variables of the pattern.
    binding scope pat source = do
      source' <- go scope source
      pat' <- go scope pat
      pure (pat', source', bind (patternBinders pat) scope)

    group scope decls = do
      let scope' = bind (declBinders decls) scope
      decls' <- mapM (go scope') decls
      pure (decls', scope')

    guard scope qualifier =
      case qualifier of
        GuardSourceSpan ann inner -> do
          (inner', scope') <- guard scope inner
          pure (GuardSourceSpan ann inner', scope')
        GuardExpr condition -> do
          condition' <- go scope condition
          pure (GuardExpr condition', scope)
        GuardPat pat source -> do
          (pat', source', scope') <- binding scope pat source
          pure (GuardPat pat' source', scope')
        GuardLet decls -> do
          (decls', scope') <- group scope decls
          pure (GuardLet decls', scope')

    statement :: scope -> DoStmt Expr -> m (DoStmt Expr, scope)
    statement scope stmt =
      case stmt of
        DoSourceSpan ann inner -> do
          (inner', scope') <- statement scope inner
          pure (DoSourceSpan ann inner', scope')
        DoBind pat source -> do
          (pat', source', scope') <- binding scope pat source
          pure (DoBind pat' source', scope')
        DoLetDecls decls -> do
          (decls', scope') <- group scope decls
          pure (DoLetDecls decls', scope')
        DoExpr body -> do
          body' <- go scope body
          pure (DoExpr body', scope)
        -- A @rec@ block is in scope in all of its statements.
        DoRecStmt statements -> do
          let scope' = bind (concatMap statementBinders statements) scope
          (statements', _) <- inSequence statement scope' statements
          pure (DoRecStmt statements', scope')

    compStatement scope stmt =
      case stmt of
        CompSourceSpan ann inner -> do
          (inner', scope') <- compStatement scope inner
          pure (CompSourceSpan ann inner', scope')
        CompGen pat source -> do
          (pat', source', scope') <- binding scope pat source
          pure (CompGen pat' source', scope')
        CompLetDecls decls -> do
          (decls', scope') <- group scope decls
          pure (CompLetDecls decls', scope')
        _ -> do
          stmt' <- gmapM (go scope) stmt
          pure (stmt', scope)

statementBinders :: DoStmt Expr -> [Text]
statementBinders stmt =
  case stmt of
    DoSourceSpan _ inner -> statementBinders inner
    DoBind pat _ -> patternBinders pat
    DoLetDecls decls -> declBinders decls
    DoExpr _ -> []
    DoRecStmt statements -> concatMap statementBinders statements

compBinders :: CompStmt -> [Text]
compBinders stmt =
  case stmt of
    CompSourceSpan _ inner -> compBinders inner
    CompGen pat _ -> patternBinders pat
    CompLetDecls decls -> declBinders decls
    _ -> []

-- | The variables that a pattern binds. A view pattern binds the variables
-- of its pattern, and not of its expression.
patternBinders :: Pattern -> [Text]
patternBinders pat =
  case pat of
    PSourceSpan _ inner -> patternBinders inner
    PVar name -> [unqualifiedNameText name]
    PAs name inner -> unqualifiedNameText name : patternBinders inner
    PNPlusK name _ -> [unqualifiedNameText name]
    PView _ inner -> patternBinders inner
    PTuple _ items -> concatMap patternBinders items
    PUnboxedSum _ _ inner -> patternBinders inner
    PList items -> concatMap patternBinders items
    PCon _ _ items -> concatMap patternBinders items
    PBuiltinCon _ _ items -> concatMap patternBinders items
    PInfix left _ right -> patternBinders left <> patternBinders right
    PStrict inner -> patternBinders inner
    PIrrefutable inner -> patternBinders inner
    PParen inner -> patternBinders inner
    PRecord _ fields _ -> concatMap (patternBinders . recordFieldValue) fields
    PTypeSig inner _ -> patternBinders inner
    _ -> []

-- | The variables that a group of local declarations binds.
declBinders :: [Decl] -> [Text]
declBinders = concatMap binders
  where
    binders decl =
      case decl of
        DeclSourceSpan _ inner -> binders inner
        DeclValue value -> valueBinders value
        _ -> []

-- | The variables that one binding binds.
valueBinders :: ValueDecl -> [Text]
valueBinders value =
  case value of
    FunctionBind name _ -> [unqualifiedNameText name]
    PatternBind _ pat _ -> patternBinders pat

-- | The scope after one group of binders with these texts. The scope gives
-- the text of the unique binder that captures each occurrence name.
--
-- A plain binder hides a unique binder of the same occurrence name in the
-- same group, in each order. For example, lens gives a lens of a data
-- family instance the signature @forall a a_0. ...@, where @a_0@ is from
-- @newName "a"@. There, an occurrence @a@ is the plain binder. Thus this
-- function binds the unique binders first and the plain binders last.
bindOccurrences :: [Text] -> Map Text Text -> Map Text Text
bindOccurrences names scope = foldl bind scope (uniques <> plains)
  where
    (uniques, plains) = List.partition (isJust . uniqueOccurrence) names
    bind current name =
      case uniqueOccurrence name of
        Just occurrence -> Map.insert occurrence name current
        Nothing -> Map.delete name current

-- | The occurrence name of the text of a unique name, as 'nameFromTree'
-- makes it.
uniqueOccurrence :: Text -> Maybe Text
uniqueOccurrence name =
  case T.breakOnEnd "#u" name of
    (prefix, number)
      | T.length prefix > 2,
        not (T.null number),
        T.all isDigit number ->
          Just (T.dropEnd 2 prefix)
    _ -> Nothing
