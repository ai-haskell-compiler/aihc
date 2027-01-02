{-# LANGUAGE ViewPatterns #-}

-- | The tails of a function body, its join points, and the constructors
-- that the tails give.
module Aihc.Fc.WorkerWrapper.Tail
  ( directTailCalls,
    constructedTails,
    tailJoins,
    joinWith,
    nameOccurrences,
    nestedTails,
    nestedFieldTails,
    buildsProduct,
    tupleLeaves,
    tupleComponent,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify (isTrivial, safePrimitiveCall)
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), retypeResult)
import Aihc.Fc.Views (castedSpine, coercionVariables, collectSpine, valueLambdas)
import Aihc.Fc.WorkerWrapper.Fresh (FreshM)
import Control.Monad (guard)
import Data.Either (isRight, rights)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set

-- | Replace each call of a function in a tail of its body, with all its
-- value arguments, by a call of its worker with the same arguments. The
-- call can give its last arguments under casts. The tails of the join
-- points are tails too. See 'splitFunction'.
directTailCalls :: Name -> Name -> Int -> Set Int -> Set Name -> Expr -> Expr
directTailCalls self workerName arity absent joins = go
  where
    go expr =
      case expr of
        ExCase scrutinee binder alternatives -> ExCase scrutinee binder (fmap (\alternative -> alternative {altRhs = go (altRhs alternative)}) alternatives)
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> ExLet (Bind binder (underLambdas rhs)) (go inner)
        ExLet bind inner -> ExLet bind (go inner)
        ExRec binds inner -> ExRec binds (go inner)
        _
          | (ExVar head', args) <- castedSpine expr,
            head' == self,
            length (rights args) == arity ->
              List.foldl' (\function argument -> either (ExTyApp function) (ExApp function) argument) (ExVar workerName) (dropAbsent args)
          | otherwise -> expr
    -- The value arguments at absent positions go.
    dropAbsent = dropFrom (0 :: Int)
    dropFrom index args =
      case args of
        [] -> []
        Left ty : rest -> Left ty : dropFrom index rest
        Right argument : rest
          | Set.member index absent -> dropFrom (index + 1) rest
          | otherwise -> Right argument : dropFrom (index + 1) rest
    underLambdas expr =
      case expr of
        ExLam binder body -> ExLam binder (underLambdas body)
        _ -> go expr

-- | Whether every tail of a body is the constructor, a call of the
-- function itself, or an unboxed parameter, and at least one tail is not
-- a call. The worker then returns fields that it has in hand: an unboxed
-- parameter is a constructor that the worker builds from its fields, and
-- a recursive call returns the fields from the worker. The binder of a
-- case on an unboxed parameter is the same value, so a tail that is that
-- binder counts as the parameter. A bang pattern and the @Strict@
-- extension give such binders.
--
-- A tail can also be the binder of a case whose alternative is the
-- constructor, because the worker has the fields in hand there, a tail
-- that raises an exception, such as the call of @error@ in the @go Nil@ of
-- an @IntMap@ fold, or a call of a local function that returns a constructed product, because
-- that function splits too and its wrapper gives the constructor. A call
-- can give its last arguments under the cast of a newtype.
constructedTails :: (Expr -> Bool) -> Name -> Set Name -> Set Name -> Set Name -> Name -> Expr -> Bool
constructedTails divergent self unboxed constructedLocals joins con body = all acceptable leaves && any constructed leaves
  where
    leaves = tails unboxed body
    tails aliases expr =
      case expr of
        ExCase scrutinee binder (NE.toList -> alternatives) ->
          let inner
                | isAlias aliases scrutinee = foldl' (\current named -> Set.insert (binderName named) current) aliases binder
                | otherwise = aliases
              byAlternative alternative
                | AltData altCon' <- altCon alternative,
                  altCon' == con =
                    foldl' (\current named -> Set.insert (binderName named) current) inner binder
                | otherwise = inner
           in concatMap (\alternative -> tails (byAlternative alternative) (altRhs alternative)) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> tails aliases (snd (valueLambdas rhs)) <> tails aliases inner
        ExLet _ inner -> tails aliases inner
        ExRec _ inner -> tails aliases inner
        _ -> [(aliases, expr)]
    isAlias aliases expr =
      case expr of
        ExVar name -> Set.member name aliases
        _ -> False
    constructed (aliases, leaf) =
      case fst (collectSpine leaf) of
        ExVar name -> name == con || Set.member name aliases
        _ -> False
    acceptable (aliases, leaf) =
      case fst (collectSpine leaf) of
        ExVar name | name == con || name == self || Set.member name aliases || Set.member name joins || Set.member name constructedLocals -> True
        _ -> case fst (castedSpine leaf) of
          ExVar name | name == self || Set.member name constructedLocals -> True
          _ -> divergent leaf

-- | The join points of a body: the lets of a lambda whose every use is a
-- saturated call in a tail of the body or of another join point. A tail
-- of a join point is a tail of the body, so the split of a constructed
-- result also returns the fields from the join point, and a call of the
-- join point stays a tail. The case of a case makes such join points,
-- and without them a function that returns through one has no
-- constructed result.
--
-- The set starts with every let of a lambda in a tail, and loses each
-- let that has a use that is not such a call, until no let goes. A let
-- that goes takes the tails of its body with it, so a use there no longer
-- counts as a call.
tailJoins :: Expr -> Set Name
tailJoins body = fixpoint (Set.fromList (tailLambdas body))
  where
    fixpoint current =
      let calls = Map.fromListWith (+) [(name, 1 :: Int) | (arities, leaf) <- tailLeaves current Map.empty body, Just name <- [joinCall arities leaf]]
          kept = Set.filter (\name -> Map.lookup name calls == Just (nameOccurrences name body)) current
       in if kept == current then current else fixpoint kept
    joinCall arities leaf =
      case collectSpine leaf of
        (ExVar name, spine)
          | Just arity <- Map.lookup name arities,
            all isRight spine,
            length spine == arity ->
              Just name
        _ -> Nothing
    -- The lets of a lambda in the tails.
    tailLambdas expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (tailLambdas . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Just _ <- joinArity binder rhs -> binderName binder : tailLambdas (snd (valueLambdas rhs)) <> tailLambdas inner
        ExLet _ inner -> tailLambdas inner
        ExRec _ inner -> tailLambdas inner
        _ -> []
    -- The number of lambdas of a let that can be a join point. A let whose
    -- type does not show the arrows cannot get a new result.
    joinArity binder rhs =
      case valueLambdas rhs of
        (parameters@(_ : _), _) | arrowCount (binderType binder) >= length parameters -> Just (length parameters)
        _ -> Nothing
    -- The tails, each with the number of lambdas of the joins in its scope.
    -- Two joins in different branches can have the same name, so a table
    -- for the whole body would mix them.
    tailLeaves current arities expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (tailLeaves current arities . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member name current -> tailLeaves current arities (snd (valueLambdas rhs)) <> tailLeaves current bound inner
          | otherwise -> tailLeaves current bound inner
          where
            name = binderName binder
            bound = Map.alter (const (joinArity binder rhs)) name arities
        ExRec _ inner -> tailLeaves current arities inner
        _ -> [(arities, expr)]
    arrowCount ty =
      case ty of
        TyFun _ _ _ result -> 1 + arrowCount result
        _ -> 0 :: Int

-- | A join point whose tails a walk rewrites, with the result type and
-- representation of the worker in its type. 'Nothing' for another let.
joinWith :: (Expr -> FreshM Expr) -> Maybe Type -> Type -> Set Name -> Bind -> Maybe (FreshM Bind)
joinWith walk returnedRep returnedType joins (Bind binder rhs) = do
  guard (Set.member (binderName binder) joins)
  let (parameters, joinBody) = valueLambdas rhs
  rep <- returnedRep
  ty <- retypeResult (length parameters) rep returnedType (binderType binder)
  pure (Bind binder {binderType = ty} . (\body -> foldr ExLam body parameters) <$> walk joinBody)

-- | The number of occurrences of a name in an expression. An occurrence
-- of a coercion variable in a coercion counts too, so that a parameter
-- that only a coercion uses is not absent.
nameOccurrences :: Name -> Expr -> Int
nameOccurrences name = go
  where
    go expr =
      case expr of
        ExVar var -> if var == name then 1 else 0
        ExLit {} -> 0
        ExApp function argument -> go function + go argument
        ExTyApp function _ -> go function
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) + go inner
        ExUnpack _ _ package inner -> go package + go inner
        ExRec binds inner -> sum (map (go . bindRhs) binds) + go inner
        ExCase scrutinee _ alternatives -> go scrutinee + sum (fmap (go . altRhs) alternatives)
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast inner coercion -> go inner + inCoercion coercion
        ExPack _ _ inner -> go inner
        ExCoercion coercion -> inCoercion coercion
        ExForeignCall _ _ arguments -> sum (map go arguments)
    inCoercion coercion = length (filter (== name) (coercionVariables coercion))

-- | Whether every tail of a body that returns an unboxed tuple gives the
-- component at a position as the one constructor of a product, and at
-- least one tail builds that constructor there. A tail can also be a call
-- of the function itself, an absurd case, or a tuple whose component is
-- an evaluated value. An unboxed parameter counts as the constructor,
-- because the worker builds it from its fields. A variable that a let
-- binds to the constructor counts as the constructor.
--
-- The component of a tuple is lazy, but the worker returns the fields of
-- the product, so it evaluates them. An unlifted field must therefore be
-- a value or a primitive call that is safe to run early. A case binder is
-- an evaluated value, because the case evaluates its scrutinee.
nestedTails :: (Expr -> Bool) -> TypeEnv -> Name -> Set Name -> Set Name -> (Expr -> Maybe Expr) -> Name -> [Type] -> Expr -> Bool
nestedTails divergent env self unboxed joins component con fields body = all acceptable leaves && any given leaves
  where
    leaves = tupleLeaves joins body
    -- A tail that gives the component, and is not a recursive call.
    given (evaluated, lets, leaf) =
      case component leaf of
        Just (ExVar name) | Set.member name evaluated || Set.member name unboxed -> True
        _ -> constructed lets leaf
    constructed lets leaf =
      case component leaf of
        Just (ExVar name) | Set.member name unboxed -> True
        Just value -> buildsProduct env lets con fields value
        Nothing -> False
    acceptable (evaluated, lets, leaf) =
      needsNoResult divergent self joins leaf
        || constructed lets leaf
        || case component leaf of
          Just (ExVar name) -> Set.member name evaluated
          _ -> False

-- | Whether every tail of a body that returns an unboxed tuple builds the
-- field at an index of the product in a component as the one constructor
-- of another product. The worker can then return the fields of that
-- product too, as 'nestedTails' describes for the component. A tail can
-- also be a call of the function itself, an absurd case, or a call of a
-- join point, whose own tails are tails of the body.
--
-- The field is lazy, so the worker must not evaluate anything for it that
-- the tail left for later. Thus each tail must build the field, as a
-- constructor application or a variable that a let binds to one. An
-- evaluated component is not enough, because its field can be a thunk.
-- An unlifted field of the inner product must be a value or a primitive
-- call that is safe to run early.
--
-- The @StateT s (ST s')@ action of a parser returns @(# s', (a, s) #)@.
-- Each tail builds the pair and the state, so the worker returns the
-- fields of the state, and a loop that the caller runs over the state
-- gets the state as a constructor.
nestedFieldTails :: (Expr -> Bool) -> TypeEnv -> Name -> Set Name -> (Expr -> Maybe Expr) -> Name -> Int -> Int -> Name -> [Type] -> Expr -> Bool
nestedFieldTails divergent env self joins component con fieldCount index fieldCon fieldFields body = all acceptable (tupleLeaves joins body)
  where
    acceptable (_, lets, leaf) =
      needsNoResult divergent self joins leaf
        || case drop index <$> (constructorArguments lets con fieldCount =<< component leaf) of
          Just (field : _) -> buildsProduct env lets fieldCon fieldFields field
          _ -> False

-- | Whether a tail does not itself build the result: an absurd case, a call
-- of the function itself, a call of a join point, or a tail that raises an
-- exception. A recursive call of an action is the call under a cast, applied
-- to the state token.
needsNoResult :: (Expr -> Bool) -> Name -> Set Name -> Expr -> Bool
needsNoResult divergent self joins leaf =
  case leaf of
    ExAbsurd {} -> True
    _
      | (ExVar head', _) <- castedSpine leaf, head' == self -> True
      | (ExVar head', _) <- collectSpine leaf, Set.member head' joins -> True
      | otherwise -> divergent leaf

-- | Whether a value is the constructor of a product, directly or through
-- variables that lets bind. An unlifted field must be a value or a
-- primitive call that is safe to run early.
buildsProduct :: TypeEnv -> Map.Map Name Expr -> Name -> [Type] -> Expr -> Bool
buildsProduct env lets con fields value =
  maybe False (and . zipWith safeField fields) (constructorArguments lets con (length fields) value)
  where
    safeField ty field = isLiftedType env ty || isTrivial field || isJust (safePrimitiveCall env field)

-- | The tails of a body that returns an unboxed tuple, each with the case
-- binders and the lets in scope. The tails of a join point are tails of
-- the body.
tupleLeaves :: Set Name -> Expr -> [(Set Name, Map.Map Name Expr, Expr)]
tupleLeaves joins = go Set.empty Map.empty
  where
    go evaluated lets expr =
      case expr of
        ExCase _ binder (NE.toList -> alternatives) -> concatMap (go (foldr (Set.insert . binderName) evaluated binder) lets . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> go evaluated lets (snd (valueLambdas rhs)) <> go evaluated lets inner
        ExLet (Bind binder rhs) inner -> go evaluated (Map.insert (binderName binder) rhs lets) inner
        ExRec _ inner -> go evaluated lets inner
        _ -> [(evaluated, lets, expr)]

-- | The component at a position of a tail that is the tuple.
tupleComponent :: Name -> Int -> Int -> Expr -> Maybe Expr
tupleComponent tupleCon size position leaf =
  case collectSpine leaf of
    (ExVar head', spine)
      | head' == tupleCon,
        values <- rights spine,
        length values == size ->
          Just (values !! position)
    _ -> Nothing

-- | The value arguments of a value that is the constructor, directly or
-- through variables that lets bind.
constructorArguments :: Map.Map Name Expr -> Name -> Int -> Expr -> Maybe [Expr]
constructorArguments lets con count value =
  case collectSpine (resolveLet lets value) of
    (ExVar head', spine)
      | head' == con,
        values <- rights spine,
        length values == count ->
          Just values
    _ -> Nothing

-- | A variable that a let binds, replaced with its right-hand side, again
-- while the result is such a variable.
resolveLet :: Map.Map Name Expr -> Expr -> Expr
resolveLet lets = go (Map.size lets)
  where
    go budget value =
      case value of
        ExVar name
          | budget > 0,
            Just rhs <- Map.lookup name lets ->
              go (budget - 1) rhs
        _ -> value
