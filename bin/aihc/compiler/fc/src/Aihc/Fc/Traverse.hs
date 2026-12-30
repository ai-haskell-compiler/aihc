-- | Traversals of the direct subexpressions of a System FC expression.
--
-- A pass writes the rules for the forms that it changes, and gives the
-- other forms to one of these functions. A traversal does not track
-- scopes. A pass that needs the binders in scope handles the binding
-- forms itself.
module Aihc.Fc.Traverse
  ( traverseSubexpressions,
    mapSubexpressions,
  )
where

import Aihc.Fc.Syntax
import Data.Functor.Identity (Identity (..))

-- | Rebuild an expression with an action on each direct subexpression, in
-- the order of the fields. An expression without a subexpression stays.
traverseSubexpressions :: (Applicative f) => (Expr -> f Expr) -> Expr -> f Expr
traverseSubexpressions action expr =
  case expr of
    ExVar {} -> pure expr
    ExLit {} -> pure expr
    ExCoercion {} -> pure expr
    ExApp function argument -> ExApp <$> action function <*> action argument
    ExTyApp function ty -> (`ExTyApp` ty) <$> action function
    ExLam binder body -> ExLam binder <$> action body
    ExTyLam binder body -> ExTyLam binder <$> action body
    ExLet bind body -> ExLet <$> onBind bind <*> action body
    ExRec binds body -> ExRec <$> traverse onBind binds <*> action body
    ExCase scrutinee binder alternatives -> (`ExCase` binder) <$> action scrutinee <*> traverse onAlternative alternatives
    ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> action scrutinee
    ExCast body coercion -> (`ExCast` coercion) <$> action body
    ExPack package witness payload -> ExPack package witness <$> action payload
    ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder <$> action package <*> action body
    ExForeignCall call types arguments -> ExForeignCall call types <$> traverse action arguments
  where
    onBind bind = (\rhs -> bind {bindRhs = rhs}) <$> action (bindRhs bind)
    onAlternative alternative = (\rhs -> alternative {altRhs = rhs}) <$> action (altRhs alternative)
{-# INLINE traverseSubexpressions #-}

-- | Rebuild an expression with a function on each direct subexpression.
mapSubexpressions :: (Expr -> Expr) -> Expr -> Expr
mapSubexpressions function = runIdentity . traverseSubexpressions (Identity . function)
{-# INLINE mapSubexpressions #-}
