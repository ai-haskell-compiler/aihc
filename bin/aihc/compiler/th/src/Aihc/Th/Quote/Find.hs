{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The search for the quotes in a syntax tree.
module Aihc.Th.Quote.Find
  ( moduleHasQuote,
    Quote (..),
    ResolvedQuote (..),
    moduleQuotes,
    traverseQuotes,
    resolvedModuleQuotes,
    bindOwnConstructors,
    quoteSplices,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse qualified as RWalk
import Aihc.Resolve.Types
  ( Entity (..),
    GlobalName (..),
    Identifier (..),
    ResolutionNamespace (..),
    ResolutionResult (..),
    ResolveError (..),
    Resolved (..),
    knownSourceSpan,
  )
import Aihc.Th.Quote.Library (isConstructorType)
import Aihc.Th.Walk (gmapM, gmapQ)
import Control.Monad.Trans.State.Strict (execState, modify')
import Data.Data (Data)
import Data.Functor.Identity (Identity (..))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Typeable (eqT, (:~:) (Refl))

-- | Whether a module has an expression quote or a name quote.
moduleHasQuote :: Module -> Bool
moduleHasQuote = any hasQuote . moduleDecls
  where
    -- The search stops at the first quote.
    hasQuote :: forall value. (Data value) => value -> Bool
    hasQuote value =
      case eqT @value @Expr of
        Just Refl
          | isQuote value -> True
        _ -> or (gmapQ hasQuote value)
    isQuote expr =
      case expr of
        ETHExpQuote {} -> True
        ETHNameQuote {} -> True
        ETHTypeNameQuote {} -> True
        ETHTypeQuote {} -> True
        ETHDeclQuote {} -> True
        ETHPatQuote {} -> True
        ETHTypedQuote {} -> True
        _ -> False

-- | A quote that this module changes.
data Quote
  = -- | @[| e |]@, with its body.
    ExpressionQuote Expr
  | -- | @'x@, with the expression of the name.
    NameQuote Expr
  | -- | @''T@, with the type of the name.
    TypeNameQuote Type
  | -- | @[t| t |]@, with its body.
    TypeQuote Type
  | -- | @[d| ds |]@, with its body.
    DeclarationQuote [Decl]
  | -- | @[p| p |]@, with its body.
    PatternQuote Pattern
  | -- | @[|| e ||]@, with its body.
    TypedQuote Expr

-- | A quote of the resolved form of a syntax tree, as 'Quote' is for the
-- parsed form.
data ResolvedQuote
  = ResolvedExpressionQuote R.Expr
  | ResolvedNameQuote R.Expr
  | ResolvedTypeNameQuote R.Type
  | ResolvedTypeQuote R.Type
  | ResolvedDeclarationQuote [R.Decl]
  | ResolvedPatternQuote R.Pattern
  | ResolvedTypedQuote R.Expr

-- | Each quote of a parsed syntax tree that is not in an expression quote.
-- 'resolvedModuleQuotes' gives the quotes of the resolved form in the same
-- order: the resolver changes the structure of infix expressions only, and
-- it keeps their operands in source order.
moduleQuotes :: (Data syntax) => syntax -> [Quote]
moduleQuotes modu = reverse (execState (traverseQuotes collectQuote modu) [])
  where
    collectQuote original quote = do
      modify' (quote :)
      pure original

-- | Visit each quote that 'moduleQuotes' gives, and replace it. The
-- function gets the expression of the quote and the quote.
traverseQuotes :: forall m syntax. (Monad m, Data syntax) => (Expr -> Quote -> m Expr) -> syntax -> m syntax
traverseQuotes onQuote = go
  where
    go :: forall value. (Data value) => value -> m value
    go value =
      case eqT @value @Expr of
        Just Refl -> expression value
        Nothing -> gmapM go value
    expression :: Expr -> m Expr
    expression expr =
      case expr of
        ETHExpQuote body -> onQuote expr (ExpressionQuote body)
        ETHNameQuote name -> onQuote expr (NameQuote name)
        ETHTypeNameQuote name -> onQuote expr (TypeNameQuote name)
        ETHTypeQuote body -> onQuote expr (TypeQuote body)
        ETHDeclQuote body -> onQuote expr (DeclarationQuote body)
        ETHPatQuote body -> onQuote expr (PatternQuote body)
        ETHTypedQuote body -> onQuote expr (TypedQuote body)
        _ -> gmapM go expr

-- | Each quote of a resolved syntax tree that is not in an expression
-- quote, in the order of 'moduleQuotes'.
resolvedModuleQuotes :: (RWalk.Walkable syntax) => syntax -> [ResolvedQuote]
resolvedModuleQuotes = RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkExpr = visit})
  where
    visit children expr =
      case expr of
        R.ETHExpQuote body -> RWalk.collected [ResolvedExpressionQuote body]
        R.ETHNameQuote name -> RWalk.collected [ResolvedNameQuote name]
        R.ETHTypeNameQuote name -> RWalk.collected [ResolvedTypeNameQuote name]
        R.ETHTypeQuote body -> RWalk.collected [ResolvedTypeQuote body]
        R.ETHDeclQuote body -> RWalk.collected [ResolvedDeclarationQuote body]
        R.ETHPatQuote body -> RWalk.collected [ResolvedPatternQuote body]
        R.ETHTypedQuote body -> RWalk.collected [ResolvedTypedQuote body]
        _ -> children expr

-- | Bind each type constructor, class, and data constructor of a quote that
-- is not in scope to the module, as 'ownQuotedName' does for a name quote. No
-- local binder can bind such a name. Thus, only a declaration splice above
-- can declare it. The package singletons-base quotes instances for a
-- newtype that a splice above declares. A variable stays unbound, because a
-- binder in the result of the splice can bind it.
bindOwnConstructors :: (ResolutionNamespace -> Text -> GlobalName) -> ResolvedQuote -> ResolvedQuote
bindOwnConstructors ownName quote =
  case quote of
    ResolvedExpressionQuote body -> ResolvedExpressionQuote (bind body)
    ResolvedTypedQuote body -> ResolvedTypedQuote (bind body)
    ResolvedTypeQuote body -> ResolvedTypeQuote (bind body)
    ResolvedPatternQuote body -> ResolvedPatternQuote (bind body)
    ResolvedDeclarationQuote body -> ResolvedDeclarationQuote (bind body)
    ResolvedNameQuote _ -> quote
    ResolvedTypeNameQuote _ -> quote
  where
    bind :: (RWalk.Walkable syntax) => syntax -> syntax
    bind = runIdentity . RWalk.walk RWalk.idWalk {RWalk.walkName = bindName, RWalk.walkExpr = bindExpr}
    bindName _ name =
      pure $ case R.nameResolution name of
        Just (ResolutionError failure)
          | resolveErrorMessage failure == "unbound" -> bound (resolveErrorNamespace failure) name
        _ -> name
    -- The resolver gives no error for a constructor in an expression quote.
    bindExpr children expr =
      case expr of
        R.EVar name | isNothing (R.nameResolution name) -> pure (R.EVar (bound ResolutionNamespaceTerm name))
        _ -> children expr
    bound namespace name
      | isConstructorType (R.nameType name),
        isNothing (R.nameQualifier name),
        isNothing (R.nameExact name) =
          name {R.nameResolution = Just (ResolutionOk (Resolved (knownSourceSpan (R.nameSourceSpan name)) (IdentifierNamed (R.nameText name)) namespace (EntityGlobal (ownName namespace (R.nameText name)))))}
      | otherwise = name

-- | The body of each expression splice, typed expression splice, type
-- splice, and pattern splice of a quote body, in source order. A splice in
-- the body of a splice is not in the result.
quoteSplices :: (Data syntax) => syntax -> [Expr]
quoteSplices = go
  where
    go :: forall value. (Data value) => value -> [Expr]
    go value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            ETHSplice body -> [body]
            ETHTypedSplice body -> [body]
            _ -> concat (gmapQ go value)
        Nothing ->
          case eqT @value @Type of
            Just Refl ->
              case value of
                TSplice body -> [body]
                _ -> concat (gmapQ go value)
            Nothing ->
              case eqT @value @Pattern of
                Just Refl ->
                  case value of
                    PSplice body -> [body]
                    _ -> concat (gmapQ go value)
                Nothing -> concat (gmapQ go value)
