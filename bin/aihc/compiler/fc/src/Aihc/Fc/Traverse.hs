-- | Traversals of the direct subexpressions of a System FC expression, and
-- of the direct parts of a coercion.
--
-- A pass writes the rules for the forms that it changes, and gives the
-- other forms to one of these functions. A traversal does not track
-- scopes. A pass that needs the binders in scope handles the binding
-- forms itself.
module Aihc.Fc.Traverse
  ( traverseSubexpressions,
    mapSubexpressions,
    anySubexpression,
    foldMapSubexpressions,
    foldlSubexpressions,
    foldMapSubcoercions,
    anySubcoercion,
    allSubcoercions,
    keepUnchanged,
  )
where

import Aihc.Fc.Syntax
import Data.Functor.Identity (Identity (..))
import Data.List qualified as List
import Data.Monoid (All (..), Any (..))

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

-- | Rewrite a part of a program, and give the old object back when the
-- rewrite changed nothing. The first action gives a count that is different
-- after each change.
--
-- A walk builds its result again, also when it changes nothing. With the
-- old object, a pass does not put one more copy of the whole program in
-- the heap, and the next passes see that the part is the same.
keepUnchanged :: (Monad m, Eq count) => m count -> (part -> m part) -> part -> m part
keepUnchanged count rewrite old = do
  before <- count
  new <- rewrite old
  after <- count
  pure (if before == after then old else new)
{-# INLINE keepUnchanged #-}

-- | Rebuild an expression with a function on each direct subexpression.
mapSubexpressions :: (Expr -> Expr) -> Expr -> Expr
mapSubexpressions function = runIdentity . traverseSubexpressions (Identity . function)
{-# INLINE mapSubexpressions #-}

-- | Whether a direct subexpression passes the test. The walk stops at the
-- first one that passes.
anySubexpression :: (Expr -> Bool) -> Expr -> Bool
anySubexpression test expr =
  case expr of
    ExVar {} -> False
    ExLit {} -> False
    ExCoercion {} -> False
    ExApp function argument -> test function || test argument
    ExTyApp function _ -> test function
    ExLam _ body -> test body
    ExTyLam _ body -> test body
    ExLet bind body -> test (bindRhs bind) || test body
    ExRec binds body -> any (test . bindRhs) binds || test body
    ExCase scrutinee _ alternatives -> test scrutinee || any (test . altRhs) alternatives
    ExAbsurd scrutinee _ -> test scrutinee
    ExCast body _ -> test body
    ExPack _ _ payload -> test payload
    ExUnpack _ _ package body -> test package || test body
    ExForeignCall _ _ arguments -> any test arguments
{-# INLINE anySubexpression #-}

-- | Combine the results of the direct subexpressions, in the order of the
-- fields.
foldMapSubexpressions :: (Monoid result) => (Expr -> result) -> Expr -> result
foldMapSubexpressions function expr =
  case expr of
    ExVar {} -> mempty
    ExLit {} -> mempty
    ExCoercion {} -> mempty
    ExApp callee argument -> function callee <> function argument
    ExTyApp callee _ -> function callee
    ExLam _ body -> function body
    ExTyLam _ body -> function body
    ExLet bind body -> function (bindRhs bind) <> function body
    ExRec binds body -> foldMap (function . bindRhs) binds <> function body
    ExCase scrutinee _ alternatives -> function scrutinee <> foldMap (function . altRhs) alternatives
    ExAbsurd scrutinee _ -> function scrutinee
    ExCast body _ -> function body
    ExPack _ _ payload -> function payload
    ExUnpack _ _ package body -> function package <> function body
    ExForeignCall _ _ arguments -> foldMap function arguments
{-# INLINE foldMapSubexpressions #-}

-- | Thread an accumulator through the direct subexpressions, in the order
-- of the fields. The step function sets how strict the accumulator is.
foldlSubexpressions :: (result -> Expr -> result) -> result -> Expr -> result
foldlSubexpressions step result expr =
  case expr of
    ExVar {} -> result
    ExLit {} -> result
    ExCoercion {} -> result
    ExApp function argument -> step (step result function) argument
    ExTyApp function _ -> step result function
    ExLam _ body -> step result body
    ExTyLam _ body -> step result body
    ExLet bind body -> step (step result (bindRhs bind)) body
    ExRec binds body -> step (List.foldl' (\current bind -> step current (bindRhs bind)) result binds) body
    ExCase scrutinee _ alternatives -> List.foldl' (\current alternative -> step current (altRhs alternative)) (step result scrutinee) alternatives
    ExAbsurd scrutinee _ -> step result scrutinee
    ExCast body _ -> step result body
    ExPack _ _ payload -> step result payload
    ExUnpack _ _ package body -> step (step result package) body
    ExForeignCall _ _ arguments -> List.foldl' step result arguments
{-# INLINE foldlSubexpressions #-}

-- | Combine the results of the direct parts of a coercion that are also
-- coercions, in the order of the fields.
foldMapSubcoercions :: (Monoid result) => (Coercion -> result) -> Coercion -> result
foldMapSubcoercions function coercion =
  case coercion of
    CoVar {} -> mempty
    CoRefl {} -> mempty
    CoAxiom {} -> mempty
    CoSym inner -> function inner
    CoTrans left right -> function left <> function right
    CoApp left right -> function left <> function right
    CoFun argument result -> function argument <> function result
    CoForAll _ body -> function body
    CoNth _ inner -> function inner
    CoLeft inner -> function inner
    CoRight inner -> function inner
    CoKind inner -> function inner
    CoTyConApp _ arguments -> foldMap function arguments
{-# INLINE foldMapSubcoercions #-}

-- | Whether a direct part of a coercion passes the test.
anySubcoercion :: (Coercion -> Bool) -> Coercion -> Bool
anySubcoercion test = getAny . foldMapSubcoercions (Any . test)
{-# INLINE anySubcoercion #-}

-- | Whether all the direct parts of a coercion pass the test.
allSubcoercions :: (Coercion -> Bool) -> Coercion -> Bool
allSubcoercions test = getAll . foldMapSubcoercions (All . test)
{-# INLINE allSubcoercions #-}
