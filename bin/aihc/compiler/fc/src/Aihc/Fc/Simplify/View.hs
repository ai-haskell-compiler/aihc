{-# LANGUAGE OverloadedStrings #-}

-- | Views of expressions that need no environment.
module Aihc.Fc.Simplify.View
  ( isConstructorValue,
    isDictionaryType,
    isInlinable,
    isCheapValue,
    isLambdaHead,
    isHeadNormal,
    constructorArgumentsReady,
    lazyOccurrence,
    hasRecursiveGroup,
    peelCasts,
    isCastedFunction,
    castChain,
    isConstructorOfTrivials,
    isCallOfTrivials,
    typeSpine,
    splitForAlls,
    isTrivial,
    rebuildSpine,
    independentLets,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Size (isLiftedBinder, isLiftedExpr, liftedCoercionOperand)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression)
import Aihc.Fc.TypeOf (TypeEnv (..), extendBinder, extendBinders, reduceType)
import Aihc.Fc.Views (Arg, collectSpine, constructorSpine, functionArity, isConstructorName, spineHead)
import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | A body that is a constructor application under lambdas and casts,
-- with any arguments. A case on a top-level value of this form selects
-- its alternative, and takes the fields that are cheap values. See
-- 'knownConstructor'.
isConstructorValue :: Expr -> Bool
isConstructorValue expr =
  case expr of
    ExTyLam _ body -> isConstructorValue body
    ExLam _ body -> isConstructorValue body
    ExCast body _ -> isConstructorValue body
    _ ->
      case spineHead expr of
        ExVar name -> isConstructorName name
        _ -> False

-- | A class dictionary type: an application of a @$Dict$@ constructor.
isDictionaryType :: Type -> Bool
isDictionaryType ty =
  case ty of
    TyApp function _ -> isDictionaryType function
    TyCon tyCon -> "$Dict$" `T.isPrefixOf` nameText tyCon
    _ -> False

-- | A body that can be inlined: a function, which is inlined at a call
-- that gives it an argument, a function under a cast, which is inlined
-- at a call that casts it back, or a trivial value. A constructor
-- application is not inlined as a value: a case on it selects a field
-- through 'knownConstructor' instead, and a copy at any other site only
-- allocates what the shared value already holds.
isInlinable :: Expr -> Bool
isInlinable body = functionArity body > 0 || isTrivial body || isCastedFunction body

-- | An expression that does no work when it is evaluated: a literal, a
-- variable, a lambda, or a constructor or partial application of cheap
-- arguments.
isCheapValue :: Map Name Int -> Expr -> Bool
isCheapValue arities expr =
  case expr of
    ExLit {} -> True
    ExVar {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    -- A primitive without arguments is a constant, such as @nullAddr#@.
    ExForeignCall call _ [] -> foreignCallConvention call == Prim
    ExTyLam _ body -> isCheapValue arities body
    ExCast body _ -> isCheapValue arities body
    ExPack _ _ payload -> isCheapValue arities payload
    ExTyApp body _ -> isCheapValue arities body
    ExApp {} ->
      case collectSpine expr of
        (ExVar name, args)
          | isConstructorName name -> cheapArgs args
          | Just arity <- Map.lookup name arities -> length [() | Right _ <- args] < arity && cheapArgs args
        _ -> False
    _ -> False
  where
    cheapArgs = all (either (const True) (isCheapValue arities))

-- | Whether an expression is a lambda under type lambdas and casts.
isLambdaHead :: Expr -> Bool
isLambdaHead expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isLambdaHead body
    ExCast body _ -> isLambdaHead body
    _ -> False

-- | Whether an expression is a constructor application or a lambda,
-- under casts and type applications. Such an expression is a value, and
-- it is not a variable. A constructor application is a value only when
-- 'constructorArgumentsReady' holds for its arguments. The code generator
-- erases a type lambda, so a type lambda is a value only when its body is
-- a value.
isHeadNormal :: TypeEnv -> Expr -> Bool
isHeadNormal types expr =
  case fst (peelCasts expr) of
    ExLam {} -> True
    ExTyLam _ body -> isHeadNormal types body
    core ->
      case collectSpine core of
        (ExVar name, arguments@(_ : _)) -> isConstructorName name && constructorArgumentsReady types arguments
        _ -> False

-- | Whether building a constructor application evaluates nothing. A
-- constructor builds an unlifted field at once, so a field that is a call,
-- as the field of @I# (listLengthFrom xs 0#)@, runs when the application is
-- built, and the call can fail. Thus each argument of an unlifted type must
-- be an atom. A lifted argument only becomes a thunk. An argument whose type
-- is not known counts as unlifted.
constructorArgumentsReady :: TypeEnv -> [Arg] -> Bool
constructorArgumentsReady types = all ready
  where
    ready argument =
      case argument of
        Left _ -> True
        Right value -> isAtom value || isLiftedExpr types value == Just True
    isAtom value =
      case fst (peelCasts value) of
        ExVar _ -> True
        ExLit {} -> True
        ExCoercion {} -> True
        ExTyApp inner _ -> isAtom inner
        ExPack _ _ payload -> isAtom payload
        _ -> False

-- | Whether a name occurs in a lazy position: under a lambda, in the
-- right-hand side of a lazy let or of a recursive group, or in a lifted
-- argument of an application. Lowering makes a thunk of an expression in
-- such a position, unless the expression is a value.
lazyOccurrence :: TypeEnv -> Name -> Expr -> Bool
lazyOccurrence env0 name = go env0 False
  where
    go env lazy expr =
      case expr of
        ExVar var -> lazy && var == name
        ExLam binder inner -> go (extendBinder env binder) True inner
        ExTyLam _ inner -> go env lazy inner
        ExLet bind inner ->
          go env (lazy || isLiftedBinder env (bindBinder bind)) (bindRhs bind)
            || go (extendBinder env (bindBinder bind)) lazy inner
        ExRec binds inner ->
          let env' = extendBinders env (map bindBinder binds)
           in any (go env' True . bindRhs) binds || go env' lazy inner
        ExCase scrutinee binder alternatives ->
          go env lazy scrutinee
            || any (\alternative -> go (extendBinders env (maybe id (:) binder (altBinders alternative))) lazy (altRhs alternative)) alternatives
        ExApp function argument -> go env lazy function || go env (lazy || liftedArgument env argument) argument
        ExTyApp function _ -> go env lazy function
        ExCast inner _ -> go env lazy inner
        ExPack _ _ payload -> go env lazy payload
        ExUnpack typeBinder binder package inner ->
          let typed = extendBinder env typeBinder
           in go env (lazy || isLiftedBinder typed binder) package
                || go (extendBinder typed binder) lazy inner
        ExForeignCall _ _ arguments -> any (go env lazy) arguments
        _ -> False
    -- A variable argument is not a thunk. An argument with no known type
    -- counts as lazy.
    liftedArgument env argument
      | isTrivial argument = False
      | otherwise = fromMaybe True (isLiftedExpr env argument)

-- | Whether an expression binds a recursive group.
hasRecursiveGroup :: Expr -> Bool
hasRecursiveGroup expr =
  case expr of
    ExRec {} -> True
    _ -> anySubexpression hasRecursiveGroup expr

-- | Strip the casts on an expression. The coercions come innermost
-- first, in the order the casts apply.
peelCasts :: Expr -> (Expr, [Coercion])
peelCasts expr =
  case expr of
    ExCast body coercion -> let (core, casts) = peelCasts body in (core, casts <> castChain coercion)
    _ -> (expr, [])

-- | Whether a body is a function under a cast, under its type lambdas.
-- See 'castedFunction'.
isCastedFunction :: Expr -> Bool
isCastedFunction body =
  case body of
    ExTyLam _ inner -> isCastedFunction inner
    ExCast function _ -> functionArity function > 0
    _ -> False

-- | The coercions that a coercion composes, the first coercion first. The
-- symmetry of a composition is the composition of the symmetries in the
-- opposite order.
castChain :: Coercion -> [Coercion]
castChain coercion =
  case coercion of
    CoTrans left right -> castChain left <> castChain right
    CoSym (CoTrans left right) -> castChain (CoSym right) <> castChain (CoSym left)
    CoSym (CoSym inner) -> castChain inner
    _ -> [coercion]

-- | A saturated constructor application whose arguments are trivial.
isConstructorOfTrivials :: Expr -> Bool
isConstructorOfTrivials expr =
  case constructorSpine expr of
    Just (_, args@(_ : _)) -> all (either (const True) isTrivial) args
    _ -> False

-- | A saturated or partial call of a variable that is not a constructor,
-- with trivial arguments and at least one value argument.
isCallOfTrivials :: Expr -> Bool
isCallOfTrivials expr =
  case collectSpine expr of
    (ExVar name, args) -> not (isConstructorName name) && any isRight args && all (either (const True) isTrivial) args
    _ -> False

-- | The head of a type application and its arguments, outermost last.
typeSpine :: Type -> (Type, [Type])
typeSpine ty =
  case ty of
    TyApp function argument -> let (headType, args) = typeSpine function in (headType, args <> [argument])
    _ -> (ty, [])

splitForAlls :: TypeEnv -> Type -> ([Binder], Type)
splitForAlls env ty =
  case ty of
    TyForAll binder body ->
      let (binders, result) = splitForAlls env body
       in (binder : binders, result)
    TyFun _ _ _ body -> splitForAlls env body
    _ ->
      let reduced = reduceType env ty
       in if reduced == ty then ([], ty) else splitForAlls env reduced

-- | An expression that costs nothing to copy.
isTrivial :: Expr -> Bool
isTrivial expr =
  case expr of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExTyApp body _ -> isTrivial body
    -- A type abstraction runs no code: an instance method that names a
    -- function at its own types, @Λa Λb. bindIO @a @b@, is an alias of
    -- that function.
    ExTyLam _ body -> isTrivial body
    ExCast body _ -> isTrivial body
    ExPack _ _ payload -> isTrivial payload
    -- A coercion between two lifted types is the same pointer, as a cast
    -- is. Thus @sentinel = unsafeCoerce# ref@ is an alias of @ref@, and
    -- @reallyUnsafePtrEquality#@ can see a thunk for it.
    ExForeignCall {} -> maybe False isTrivial (liftedCoercionOperand expr)
    _ -> False

rebuildSpine :: Expr -> [Arg] -> Expr
rebuildSpine = List.foldl' apply
  where
    apply function arg =
      case arg of
        Left ty -> ExTyApp function ty
        Right argument -> ExApp function argument

-- | The lets at the front of an expression that do not use the given
-- name, and the rest. A case that only evaluates that name, which already
-- holds a value, is passed over and dropped. A let stops the walk when its
-- binder is one of the given names that must stay free.
independentLets :: Name -> Set Name -> Expr -> ([Bind], Expr)
independentLets name outside expr =
  case expr of
    ExCase (ExVar var) Nothing (Alt AltDefault [] [] rest NE.:| [])
      | var == name -> independentLets name outside rest
    ExLet bind rest
      | not (exprMentionsFree name (bindRhs bind)),
        Set.notMember (binderName (bindBinder bind)) outside,
        binderName (bindBinder bind) /= name ->
          first (bind :) (independentLets name outside rest)
    _ -> ([], expr)
