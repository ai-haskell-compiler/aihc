{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The number of arguments of a value, and the partial applications.
module Aihc.Fc.Simplify.Arity
  ( withLocalPartial,
    arityInScope,
    withLocalArities,
    castedFunctionArity,
    valueArity,
    movableArity,
    localPartialHead,
    isPartialApplication,
    isPartialWithWork,
    bindPartialArguments,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.View (isTrivial, rebuildSpine)
import Aihc.Fc.Simplify.Primitive (safePrimitiveCall)
import Aihc.Fc.Simplify.Env (Simpl (..), SimplFixed (..), SimplM, freshLocal, freshenExpr)
import Aihc.Fc.Size (isLiftedBinder, isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), exprType)
import Aihc.Fc.Views (castedSpine, collectSpine, constructorSpine, isConstructorName)
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Either (isRight, rights)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)

-- | Record a lifted binding of a partial application of a known function
-- to variables and literals:
--
-- > let c = foldlStrictFB k in ... c x rest accumulator ...
--
-- The binding does no work, and a copy of it at a call does none. Thus a
-- call of the binder becomes a call of the function, which the inliner
-- can copy, at each call and not only at one use. The binding stays for
-- the uses that are not calls.
withLocalPartial :: TypeEnv -> Map Name Int -> SimplFixed -> Binder -> Expr -> Map Name Expr -> Map Name Expr
withLocalPartial types arities fixed binder rhs partials
  | isLiftedBinder types binder,
    (ExVar _, arguments) <- collectSpine rhs,
    any isRight arguments,
    all (either (const True) plain) arguments,
    valueArity (arityIn arities fixed) rhs > 0 =
      Map.insert (binderName binder) rhs partials
  | otherwise = partials
  where
    plain argument = case argument of
      ExVar {} -> True
      ExLit {} -> True
      _ -> isLiteralConstructor argument

-- | The arity of a function in scope, a local function first. The union
-- of the two maps would cost a new map for each question.
arityInScope :: Simpl -> Name -> Maybe Int
arityInScope env = arityIn (spLocalArities env) (spFixed env)

arityIn :: Map Name Int -> SimplFixed -> Name -> Maybe Int
arityIn arities fixed name = Map.lookup name arities <|> Map.lookup name (spArity fixed)

-- | Record the arity of each binding of a lifted lambda as a local
-- function. See 'spLocalArities'.
withLocalArities :: TypeEnv -> [Bind] -> Map Name Int -> Map Name Int
withLocalArities types binds arities0 = List.foldl' add arities0 binds
  where
    add arities bind
      | arity > 0, isLiftedBinder types (bindBinder bind) = Map.insert (binderName (bindBinder bind)) arity arities
      | otherwise = arities
      where
        arity = castedFunctionArity (bindRhs bind)

-- | The lambdas of a function, through type lambdas and casts. A
-- function whose result is a newtype of a function, such as a
-- @StateT@ action over @ST@, has the lambdas of that function under a
-- cast. A call of the function with fewer arguments does no work.
castedFunctionArity :: Expr -> Int
castedFunctionArity expr =
  case expr of
    ExLam _ body -> 1 + castedFunctionArity body
    ExTyLam _ body -> castedFunctionArity body
    ExCast body _ -> castedFunctionArity body
    _ -> 0

-- | How many more value arguments a value takes before it does work.
--
-- A lambda takes the arguments it binds. A partial application of a known
-- function takes the arguments it still lacks, and its arguments must be
-- trivial, because moving the application under a lambda would otherwise
-- build its thunks once for each call.
--
-- A cast looks through to a partial application but not to a lambda. A
-- saturated call of a known function allocates nothing whatever casts
-- stand between the two, while a lambda that a cast keeps from its
-- arguments still needs its closure.
valueArity :: (Name -> Maybe Int) -> Expr -> Int
valueArity arities expr =
  case expr of
    ExLam _ body -> 1 + valueArity arities body
    ExTyLam _ body -> valueArity arities body
    _ ->
      case castedSpine expr of
        (ExVar name, args)
          | not (isConstructorName name),
            Just arity <- arities name,
            given <- length [() | Right _ <- args],
            given < arity,
            all (either (const True) isAtomArgument) args ->
              arity - given
        _ -> 0

-- | How many more value arguments the right-hand side of a binding takes
-- before it does work, for the move of the binding to its one call.
--
-- This is 'valueArity', but it also looks through a cast to a lambda.
-- The move is permitted only when the call casts the name back, see
-- 'castedBackUses'. Then 'mkCast' cancels the two casts at the call, and
-- the lambda lands on its arguments.
movableArity :: (Name -> Maybe Int) -> Expr -> (Int, Maybe Coercion)
movableArity arities expr =
  case expr of
    ExCast inner coercion
      | arity <- valueArity arities inner,
        arity > 0 ->
          (arity, Just coercion)
    _ -> (valueArity arities expr, Nothing)

-- | The head of a call with the local partial application in it in place
-- of its binder: the binder under casts, applications and type
-- applications.
localPartialHead :: Simpl -> Expr -> Maybe Expr
localPartialHead env expr =
  case expr of
    ExVar name -> Map.lookup name (spLocalPartials env)
    ExCast inner coercion -> (`ExCast` coercion) <$> localPartialHead env inner
    ExApp function argument -> (`ExApp` argument) <$> localPartialHead env function
    ExTyApp function ty -> (`ExTyApp` ty) <$> localPartialHead env function
    _ -> Nothing

-- | Whether an expression is a call of a known function with fewer value
-- arguments than its arity.
isPartialApplication :: Simpl -> Expr -> Bool
isPartialApplication env expr =
  case collectSpine expr of
    (ExVar function, args)
      | not (isConstructorName function),
        Just arity <- arityInScope env function,
        given <- length (rights args),
        given > 0 ->
          given < arity
    _ -> False

-- | Whether an expression is a partial application of a known function
-- that has lets around it or an argument that is not trivial. See
-- 'bindPartialArguments'.
isPartialWithWork :: Simpl -> Expr -> Bool
isPartialWithWork env expr =
  case collectSpine (afterLets expr) of
    (ExVar function, args)
      | not (isConstructorName function),
        Just arity <- arityInScope env function,
        given <- length (rights args),
        given > 0,
        given < arity ->
          hasLets || not (all isAtomArgument (rights args))
    _ -> False
  where
    hasLets = case expr of
      ExLet {} -> True
      _ -> False
    afterLets current =
      case current of
        ExLet _ inner -> afterLets inner
        _ -> current

-- | A trivial argument, or a constructor applied to literals. The lifting
-- of constants makes such a constructor a top-level value, so a copy of
-- it at each call allocates nothing, and a call that takes it apart sees
-- the constructor: call-pattern specialisation keys a copy of a loop on it.
isAtomArgument :: Expr -> Bool
isAtomArgument expr = isTrivial expr || isLiteralConstructor expr

-- | A constructor applied to type arguments and to literals only.
isLiteralConstructor :: Expr -> Bool
isLiteralConstructor expr =
  case constructorSpine expr of
    Just (_, args) -> all (either (const True) isLiteral) args
    Nothing -> False
  where
    isLiteral value =
      case value of
        ExLit {} -> True
        _ -> False

-- | Bind the arguments of a partial application of a known function by
-- lets in front of it, and move the lets around it to the front. Each
-- argument of the application is then an atom, see 'isAtomArgument', and
-- 'withLocalPartial' records it: each call of its binder is a call of the
-- function. The inliner binds the lazy argument of @>>@ in this form:
-- @let k = go (I32# (acc .|. bits)) n in case chain of ...@, where @k@ is
-- an action of a @StateT@ over @ST@ that each branch runs.
--
-- A lazy argument gets a lazy let, which builds the thunk that the
-- partial application built. The let of the partial application is lazy
-- too, so the program computes an unlifted argument when it evaluates the
-- binder. An effect can run before that point, or the program can have no
-- such point. A strict let in front runs at once. Thus only a primitive
-- call that is safe to run early can have one, see 'safePrimitiveCall'. A
-- read of memory can not: in @poke p x >> f (indexCharOffAddr# p 0#)@, it
-- must see the write. The same rule holds for the strict lets around the
-- application.
-- 'Nothing' means an argument has no type, or an argument or a let is an
-- unlifted value of another form.
bindPartialArguments :: Simpl -> Expr -> SimplM (Maybe ([Bind], Expr))
bindPartialArguments env expr0 = do
  expr <- freshenExpr expr0
  let (lets, inner) = splitLets expr
      (headExpr, args) = collectSpine inner
  bound <- mapM argument args
  pure $ do
    guard (all movable lets)
    pieces <- sequence bound
    Just (lets <> concatMap fst pieces, rebuildSpine headExpr (map snd pieces))
  where
    splitLets current =
      case current of
        ExLet bind inner -> let (lets, rest) = splitLets inner in (bind : lets, rest)
        _ -> ([], current)
    movable (Bind binder value) =
      isLiftedBinder (spEnv env) binder || isTrivial value || isJust (safePrimitiveCall (spEnv env) value)
    argument arg =
      case arg of
        Left ty -> pure (Just ([], Left ty))
        Right value
          | isAtomArgument value -> pure (Just ([], Right value))
          | Just ty <- exprType (spEnv env) value,
            isLiftedType (spEnv env) ty || isJust (safePrimitiveCall (spEnv env) value) -> do
              name <- freshLocal (Name "argument" SortValue (OriginLocal (Unique 0)))
              pure (Just ([Bind (Binder name ty) value], Right (ExVar name)))
          | otherwise -> pure Nothing
