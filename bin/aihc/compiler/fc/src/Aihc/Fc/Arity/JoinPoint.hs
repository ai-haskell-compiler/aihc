
-- | Join points: the lets of lambdas that a body only calls in its tail.
module Aihc.Fc.Arity.JoinPoint
  ( joinBody,
    valueCount,
    spine,
    foldValueArguments,
    joinVerdicts,
  )
where

import Aihc.Fc.Arity.Analysis (Arg)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Views (exprMentionsAny)
import Data.Either (rights)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | The body of a join point: a let of lambdas whose binder the body
-- only calls in its tail, with all the arguments of the lambdas.
--
-- The walk asks this for each let again in each walk of the uses of
-- a binder around it. Thus the answers come from one table of the
-- whole body. See 'joinVerdicts'. A binder name that has lets with
-- different answers is not in the table, and its lets get a walk of
-- their own.
joinBody :: Map Name (Maybe (Maybe Bool)) -> Name -> Expr -> Expr -> Maybe (Expr, Bool)
joinBody verdicts binder rhs inner =
  let (lambdas, joinBody') = joinLambdas rhs
   in if lambdas > 0
        then case Map.lookup binder verdicts of
          Just (Just verdict) -> (,) joinBody' <$> verdict
          _ -> (,) joinBody' <$> tailCalls binder lambdas inner
        else Nothing

-- | 'Just' when the body only calls the binder in its tail, with at
-- least the arguments of its lambdas. 'True' when no call gives exactly
-- those arguments, so that each call applies the result.
tailCalls :: Name -> Int -> Expr -> Maybe Bool
tailCalls binder lambdas expr =
  case spine expr of
    (ExVar name, arguments)
      | name == binder ->
          if valueCount arguments >= lambdas && not (any (mentions binder) (rights arguments))
            then Just (valueCount arguments > lambdas)
            else Nothing
    (function, arguments) | not (null arguments) || isVar function -> absent (function : rights arguments)
    _ -> case expr of
      ExLet bind inner -> absent [bindRhs bind] >> tailCalls binder lambdas inner
      ExUnpack _ _ package inner -> absent [package] >> tailCalls binder lambdas inner
      ExRec binds inner -> absent (map bindRhs binds) >> tailCalls binder lambdas inner
      ExCase scrutinee _ alternatives -> absent [scrutinee] >> (and <$> traverse (tailCalls binder lambdas . altRhs) (NE.toList alternatives))
      ExCast inner _ -> tailCalls binder lambdas inner
      _ -> absent [expr]
  where
    absent exprs = if any (mentions binder) exprs then Nothing else Just True

-- | Whether an expression is a variable.
isVar :: Expr -> Bool
isVar expr = case expr of
  ExVar _ -> True
  _ -> False

-- | Whether an expression names the variable.
mentions :: Name -> Expr -> Bool
mentions binder = exprMentionsAny (Set.singleton binder)

-- | The number of value arguments of an application.
valueCount :: [Arg] -> Int
valueCount arguments = foldValueArguments (\count _ _ -> count + 1) (0 :: Int) arguments

-- | The head of an application and its arguments, through casts on the
-- function.
spine :: Expr -> (Expr, [Either Type Expr])
spine = go []
  where
    go arguments expr =
      case expr of
        ExApp function argument -> go (Right argument : arguments) function
        ExTyApp function argument -> go (Left argument : arguments) function
        ExCast function _ | not (null arguments) -> go arguments function
        _ -> (expr, arguments)

-- | Fold over the value arguments of an application, each with its
-- position among the value arguments. The walks do this at each call, so
-- the fold makes no list of the positions.
foldValueArguments :: (a -> Int -> Expr -> a) -> a -> [Either Type Expr] -> a
foldValueArguments step = go 0
  where
    go !_ !acc [] = acc
    go index acc (argument : rest) =
      case argument of
        Left _ -> go index acc rest
        Right value -> go (index + 1) (step acc index value) rest

-- | The number of leading value lambdas of an expression, through type
-- lambdas, and the body under them.
joinLambdas :: Expr -> (Int, Expr)
joinLambdas expr =
  case expr of
    ExLam _ inner -> let (count, body') = joinLambdas inner in (count + 1, body')
    ExTyLam _ inner -> joinLambdas inner
    _ -> (0, expr)

-- | The uses of the names in an expression. The map has each name that
-- is the head of a call in the tail of the expression, with the smallest
-- number of value arguments of such a call. The set has each name with a
-- use that is not such a call. A name in the set can be in the map too.
data TailUses = TailUses !(Map Name Int) !(Set Name)

instance Semigroup TailUses where
  TailUses calls others <> TailUses calls' others' = TailUses (Map.unionWith min calls calls') (Set.union others others')

instance Monoid TailUses where
  mempty = TailUses Map.empty Set.empty

-- | Whether each let of lambdas in an expression is a join point: its
-- body only calls the binder in its tail, with at least the arguments of
-- the lambdas. 'Just' 'True' when no call gives exactly those arguments.
-- The key is the name of the binder. A name whose lets disagree has
-- 'Nothing'.
--
-- One walk from the leaves gives the uses of every name in each part.
-- Thus the cost does not grow with the depth of the lets: a walk of the
-- body of each let was quadratic in a chain of lets. As that walk did,
-- this one reads names only, and a binder hides no name.
joinVerdicts :: Expr -> Map Name (Maybe (Maybe Bool))
joinVerdicts expr0 = snd (tailUses expr0 Map.empty)
  where
    -- The uses in an expression, where its tail is the tail.
    tailUses expr !table =
      case spine expr of
        (ExVar name, arguments) ->
          let (TailUses _ others, table') = otherUses (rights arguments) table
           in (TailUses (Map.singleton name (length (rights arguments))) others, table')
        (function, arguments@(_ : _)) -> otherUses (function : rights arguments) table
        _ -> case expr of
          ExLet bind inner ->
            let (rhsUses, table1) = otherUses [bindRhs bind] table
                (innerUses, table2) = tailUses inner table1
             in (rhsUses <> innerUses, recordJoin bind innerUses table2)
          ExUnpack _ _ package inner ->
            let (packageUses, table1) = otherUses [package] table
                (innerUses, table2) = tailUses inner table1
             in (packageUses <> innerUses, table2)
          ExRec binds inner ->
            let (rhsUses, table1) = otherUses (map bindRhs binds) table
                (innerUses, table2) = tailUses inner table1
             in (rhsUses <> innerUses, table2)
          ExCase scrutinee _ alternatives ->
            let step (uses, current) alternative =
                  let (uses', next) = tailUses (altRhs alternative) current
                   in (uses <> uses', next)
             in List.foldl' step (otherUses [scrutinee] table) (NE.toList alternatives)
          ExCast inner _ -> tailUses inner table
          ExPack _ _ inner -> otherUses [inner] table
          ExLam _ inner -> otherUses [inner] table
          ExTyLam _ inner -> otherUses [inner] table
          ExAbsurd scrutinee _ -> otherUses [scrutinee] table
          ExForeignCall _ _ arguments -> otherUses arguments table
          _ -> (mempty, table)
    -- The uses in expressions that are not in the tail.
    otherUses exprs table0 = List.foldl' step (mempty, table0) exprs
      where
        step (uses, table) expr =
          let (TailUses calls others, table') = tailUses expr table
           in (uses <> TailUses Map.empty (Set.union others (Map.keysSet calls)), table')
    recordJoin bind (TailUses calls others) table
      | lambdas > 0 = Map.insertWith (\new old -> if old == new then old else Nothing) binder (Just verdict) table
      | otherwise = table
      where
        binder = binderName (bindBinder bind)
        lambdas = fst (joinLambdas (bindRhs bind))
        verdict
          | Set.member binder others = Nothing
          | otherwise = case Map.lookup binder calls of
              Nothing -> Just True
              Just count
                | count >= lambdas -> Just (count > lambdas)
                | otherwise -> Nothing
