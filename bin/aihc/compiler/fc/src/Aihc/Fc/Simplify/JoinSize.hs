{-# LANGUAGE ViewPatterns #-}

-- | The size of join points, and the growth from their copies.
module Aihc.Fc.Simplify.JoinSize
  ( largeJoinPoint,
    joinSmallSize,
    joinCopyLimit,
    joinCopyGrowth,
    expandedSize,
    expandedSizeWith,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.Occurrence (Occurrences (..), occurrences, unused)
import Aihc.Fc.Simplify.Env (Simpl (..))
import Aihc.Fc.Simplify.Known (argumentKnown)
import Aihc.Fc.Size (exprSize, exprSizeAtMost, exprSizeWith)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (foldlSubexpressions)
import Aihc.Fc.TypeOf (TypeEnv (..))
import Aihc.Fc.Views (castedSpine, coercionVariables, collectSpine, functionArity)
import Data.Either (rights)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

-- | Whether a let binds a join point whose copies would be large: a
-- function that the body calls more than once, always with all its
-- arguments and in tail position, and whose body is larger than
-- 'joinSmallSize'. A call that gives a known constructor to a parameter
-- that the body scrutinises counts the alternative that its copy keeps,
-- as in 'joinCopyGrowth'. Such a join point is not large when its copies
-- add little, so each call can take a copy that selects its alternative.
largeJoinPoint :: Simpl -> Name -> Expr -> Expr -> Bool
largeJoinPoint env name rhs body =
  case occurrences name body of
    Occurrences uses _ ->
      uses > 1
        && not (exprSizeAtMost (spEnv env) joinSmallSize (lambdaBody rhs))
        -- The test of the tail calls is a cheaper walk than the growth,
        -- which sizes the body again for each call.
        && onlyTailCalls name (functionArity rhs) body
        && joinCopyGrowth env name rhs body > joinCopyLimit
  where
    lambdaBody expr =
      case expr of
        ExLam _ inner -> lambdaBody inner
        ExTyLam _ inner -> lambdaBody inner
        _ -> expr

-- | Whether every occurrence of the name in the expression is a call in a
-- tail of the expression with at least the given number of value
-- arguments. A cast around the call, or around its head, does not change
-- its position: lowering erases it.
onlyTailCalls :: Name -> Int -> Expr -> Bool
onlyTailCalls name arity = go
  where
    go expr =
      case expr of
        ExLet bind body -> unused name (bindRhs bind) && go body
        ExRec binds body -> all (unused name . bindRhs) binds && go body
        ExCase scrutinee _ alternatives -> unused name scrutinee && all (go . altRhs) alternatives
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> unused name package && go body
        _ ->
          case castedSpine expr of
            (ExVar head', args)
              | head' == name -> length (rights args) >= arity && all (either (const True) (unused name)) args
            _ -> unused name expr

-- | The largest body of a join point that is always copied.
joinSmallSize :: Int
joinSmallSize = 10

-- | The largest growth that the copies of one join point may add. A
-- larger join point stays a function.
joinCopyLimit :: Int
joinCopyLimit = 20

-- | What the copies of a join point at its calls add over the one body it
-- has in the case of a case. A call that gives a known constructor to a
-- parameter that the body scrutinises takes a copy in which that case
-- selects its alternative, so the copy counts that alternative alone, as
-- 'estimateGrowth' counts the copy of a candidate. The 'Ordering' of a
-- comparison is such an argument: @case (case c of {0# -> EQ; ...}) of
-- y {_ -> ...case y of {EQ -> a; _ -> b}}@ has a join point that each
-- tail calls with a constructor, and each copy keeps one alternative.
--
-- When an occurrence of the join point is not a call with its arguments,
-- each use counts the whole body.
joinCopyGrowth :: Simpl -> Name -> Expr -> Expr -> Int
joinCopyGrowth env name rhs expr
  | length calls == uses = sum (map callSize calls) - size
  | otherwise = (uses - 1) * size
  where
    size = expandedSize env rhs
    uses = case occurrences name expr of Occurrences count _ -> count
    parameters = lambdaBinders rhs
    body = lambdaInner rhs
    lambdaInner e =
      case e of
        ExLam _ inner -> lambdaInner inner
        _ -> e
    calls = joinCalls name (length parameters) expr
    knownOf arguments = Map.fromList [(binderName binder, value) | (binder, argument) <- zip parameters arguments, Just value <- [argumentKnown env argument]]
    -- Calls that know the same arguments give copies of the same size.
    -- Thus each different set of known arguments sizes the body once.
    knownSizes = Map.fromSet (exprSizeWith (spEnv env) `flip` body) (Set.fromList (filter (not . Map.null) (map knownOf calls)))
    callSize arguments =
      let known = knownOf arguments
       in if Map.null known then size else knownSizes Map.! known
    lambdaBinders e =
      case e of
        ExLam binder inner -> binder : lambdaBinders inner
        _ -> []

-- | The value arguments of each call of a name that gives it the given
-- number of them.
joinCalls :: Name -> Int -> Expr -> [[Expr]]
joinCalls name arity = go
  where
    go expr =
      case collectSpine expr of
        (ExVar var, args)
          | var == name,
            values <- rights args,
            length values == arity ->
              values : concatMap go values
        (function, args) -> bare function <> concatMap go (rights args)
    bare expr =
      case expr of
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) <> go inner
        ExRec binds inner -> concatMap (go . bindRhs) binds <> go inner
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee <> concatMap (go . altRhs) alternatives
        ExForeignCall _ _ args -> concatMap go args
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package inner -> go package <> go inner
        _ -> []

-- | The size of an expression with what it becomes: a binder whose one
-- use takes a copy of its right-hand side is that right-hand side at
-- each occurrence. A copy that counts such a binder as one node would
-- otherwise look free and bring the whole right-hand side with it.
expandedSize :: Simpl -> Expr -> Int
expandedSize = expandedSizeWith exprSize

-- | 'expandedSize' with the given measure of the size.
expandedSizeWith :: (TypeEnv -> Expr -> Int) -> Simpl -> Expr -> Int
expandedSizeWith measure env expr
  | Map.null (spDone env) = measure (spEnv env) expr
  | otherwise = measure (spEnv env) expr + go 0 expr
  where
    -- Share each size across uses, but do not evaluate unused bodies.
    sizes = LazyMap.map (measure (spEnv env)) (spDone env)
    weight name = Map.findWithDefault 0 name sizes
    -- Count all expression and coercion uses, as 'occurrences' does.
    -- One scan replaces a separate scan for each name in 'spDone'.
    go !size body =
      case body of
        ExVar name -> size + weight name
        ExCast inner coercion -> coercionSize (go size inner) coercion
        ExCoercion coercion -> coercionSize size coercion
        _ -> foldlSubexpressions go size body
    coercionSize size coercion = List.foldl' (\total name -> total + weight name) size (coercionVariables coercion)
