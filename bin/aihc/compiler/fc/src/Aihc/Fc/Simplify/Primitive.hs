{-# LANGUAGE OverloadedStrings #-}

-- | Primitive and foreign calls: their signatures, and which of them are
-- pure or safe to run early.
module Aihc.Fc.Simplify.Primitive
  ( nameTextIs,
    repeatablePrimitive,
    primitiveSignature,
    foreignSignature,
    isPurePrimitiveCall,
    safePrimitiveCall,
    Evaluation (..),
    unliftedValue,
    safePrimitive,
    mentionsStateToken,
    pureSelection,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.View (isTrivial, typeSpine)
import Aihc.Fc.Size (isLiftedBinder, isLiftedExpr, isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), caseResultType, reduceType, repOf, substType, viewForAll, viewFun)
import Aihc.Fc.Views (collectSpine, isConstructorName)
import Control.Monad (foldM)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T

-- | Whether a name has the text.
nameTextIs :: Name -> Text -> Bool
nameTextIs name text = nameText name == text

-- | Whether a primitive call gives the same result at each evaluation and
-- has no effect: a safe primitive, the state token @realWorld#@, a
-- @touch#@, or a read of memory at an address with the token
-- @realWorld#@.
repeatablePrimitive :: Text -> [Expr] -> Bool
repeatablePrimitive name arguments =
  isSafePrimitive name
    || name == "realWorld#"
    || name == "touch#"
    || ("read" `T.isPrefixOf` name && "OffAddr#" `T.isSuffixOf` name && any isRealWorld arguments)
  where
    isRealWorld argument =
      case argument of
        ExForeignCall call _ [] -> nameText (foreignCallName call) == "realWorld#"
        _ -> False

-- | The argument types and the result type of a primitive call at its
-- type arguments.
primitiveSignature :: TypeEnv -> ForeignCall -> [Type] -> Maybe ([Type], Type)
primitiveSignature env call types = foldM instantiate (foreignCallType call) types >>= foreignSignature env
  where
    instantiate ty argument = do
      (binder, body) <- viewForAll env ty
      Just (substType (binderName binder) argument body)

-- | The argument types and the result type of a foreign type without
-- binders.
foreignSignature :: TypeEnv -> Type -> Maybe ([Type], Type)
foreignSignature env ty =
  case viewFun env ty of
    Just (_, _, argument, result) -> do
      (arguments, final) <- foreignSignature env result
      Just (argument : arguments, final)
    Nothing
      | Just _ <- viewForAll env ty -> Nothing
      | otherwise -> Just ([], ty)

-- | A primitive call that a binder may stand for at every later use: its
-- arguments are trivial, so it reads only values, and its type mentions
-- no state token, so it neither performs an effect nor depends on one.
isPurePrimitiveCall :: TypeEnv -> Expr -> Bool
isPurePrimitiveCall env expr =
  case expr of
    ExForeignCall call types arguments ->
      foreignCallConvention call == Prim
        && null types
        && all isTrivial arguments
        && case foreignSignature env (foreignCallType call) of
          Just (argumentTypes, resultType) -> not (any (mentionsState env) (resultType : argumentTypes))
          Nothing -> False
    _ -> False

-- | Whether a type mentions a state token or a mutable or address type.
mentionsState :: TypeEnv -> Type -> Bool
mentionsState env ty =
  case typeSpine (reduceType env ty) of
    (TyCon name, args) -> nameText name `elem` ["State#", "MutVar#", "MVar#", "TVar#", "MutableArray#", "MutableByteArray#", "SmallMutableArray#", "MutableArrayArray#", "Weak#", "StablePtr#", "StableName#", "ThreadId#", "BCO", "Addr#"] || any (mentionsState env) args
    (_, args) -> any (mentionsState env) args

-- | The unlifted result type of a primitive call that is safe to run
-- early: a call of an arithmetic, comparison, bit or conversion primitive
-- on trivial arguments or on such calls. It has no effect, it reads no
-- memory, and it cannot fail. A division can fail, so it is not safe.
--
-- A case whose scrutinee is such a call or an unlifted trivial value, and
-- whose alternatives are literals or the default with such calls or
-- trivial values on the right, is safe too. It only selects one of its
-- alternatives, as @x < 0@ does in an arithmetic shift of @snappy-hs@.
safePrimitiveCall :: TypeEnv -> Expr -> Maybe Type
safePrimitiveCall = unliftedValue Speculative

-- | Where an unlifted value runs, as 'unliftedValue' examines it.
data Evaluation
  = -- | Before the point where the program evaluates it, or at a point
    -- where the program does not evaluate it at all.
    Speculative
  | -- | Before the point where the program evaluates it, with no effect
    -- between the two points. A read of memory or a division can run
    -- there, because the program runs it after that point on every path.
    Forced
  deriving (Eq)

-- | The unlifted result type of a primitive call, or of a case that
-- selects such a call, that can run at an earlier point as the
-- 'Evaluation' says. A call that uses a state token is never such a call.
unliftedValue :: Evaluation -> TypeEnv -> Expr -> Maybe Type
unliftedValue evaluation env expr =
  case expr of
    ExForeignCall call [] arguments
      | foreignCallConvention call == Prim,
        evaluation == Forced || isSafePrimitive (nameText (foreignCallName call)) || isSafeDivision (nameText (foreignCallName call)) arguments,
        all operand arguments,
        Just (argumentTypes, resultType) <- foreignSignature env (foreignCallType call),
        nameText (foreignCallName call) `elem` safeAddressPrimitives || not (any mentionsEffect (resultType : argumentTypes)) ->
          primitiveResult resultType
    ExCase scrutinee binder alternatives
      | unliftedOperand scrutinee,
        not (any (isLiftedBinder env) binder),
        all selection alternatives,
        Just resultType <- caseResultType env binder alternatives ->
          primitiveResult resultType
    _ -> Nothing
  where
    operand argument = isTrivial argument || isJust (unliftedValue evaluation env argument)
    unliftedOperand argument
      | isTrivial argument = isLiftedExpr env argument == Just False
      | otherwise = isJust (unliftedValue evaluation env argument)
    selection alternative =
      case alternative of
        Alt (AltData _) _ _ _ -> False
        Alt _ [] [] rhs -> operand rhs
        _ -> False
    mentionsEffect ty =
      case evaluation of
        Speculative -> mentionsState env ty
        Forced -> mentionsStateToken env ty
    -- One primitive value: not a tuple, and not a heap object.
    primitiveResult resultType
      | Just (TyCon _) <- reduceType env <$> repOf env resultType,
        not (isLiftedType env resultType) =
          Just resultType
      | otherwise = Nothing

-- | Whether a primitive call is safe to run early when its arguments are.
-- See 'safePrimitiveCall', which also examines the arguments.
safePrimitive :: TypeEnv -> ForeignCall -> [Expr] -> Bool
safePrimitive env call arguments =
  foreignCallConvention call == Prim
    && (isSafePrimitive name || isSafeDivision name arguments)
    && (name `elem` safeAddressPrimitives || not (mentionsStateType (foreignCallType call)))
  where
    name = nameText (foreignCallName call)
    mentionsStateType ty =
      case foreignSignature env ty of
        Just (argumentTypes, resultType) -> any (mentionsState env) (resultType : argumentTypes)
        Nothing -> True

-- | Whether a type mentions a state token.
mentionsStateToken :: TypeEnv -> Type -> Bool
mentionsStateToken env ty =
  case typeSpine (reduceType env ty) of
    (TyCon name, args) -> nameText name == "State#" || any (mentionsStateToken env) args
    (TyFun _ _ argument result, args) -> any (mentionsStateToken env) (argument : result : args)
    (TyForAll _ body, args) -> any (mentionsStateToken env) (body : args)
    (TyExists _ body, args) -> any (mentionsStateToken env) (body : args)
    (_, args) -> any (mentionsStateToken env) args

-- | The primitives that cannot fail and read no memory. The arithmetic
-- and the comparisons of addresses read no memory either.
isSafePrimitive :: Text -> Bool
isSafePrimitive name =
  name `elem` safeAddressPrimitives
    || not (any (`T.isInfixOf` name) ["quot", "rem", "div", "mod", "index", "read", "write", "Addr", "Array"])
      && ( T.all (`elem` ("+-*=/<>#" :: String)) name
             || any (`T.isPrefixOf` name) safePrefixes
             || "To" `T.isInfixOf` name
         )
  where
    safePrefixes =
      [ "plus",
        "minus",
        -- The narrow subtractions, such as @subWord32#@ and @subInt8#@,
        -- wrap around and cannot fail.
        "sub",
        "times",
        "negate",
        "eq",
        "ne",
        "lt",
        "le",
        "gt",
        "ge",
        "and",
        "or",
        "xor",
        "not",
        "narrow",
        "unchecked",
        "int2",
        "word2",
        "float2",
        "double2",
        "chr#",
        "ord#",
        "compare"
      ]

-- | The primitives on addresses that only compute with the address. They
-- read no memory, so they are safe to run early, though an address can
-- point to memory that changes.
safeAddressPrimitives :: [Text]
safeAddressPrimitives =
  ["plusAddr#", "minusAddr#", "eqAddr#", "neAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#"]

-- | Whether a call is a division by a literal that cannot fail: a
-- quotient or a remainder of a machine integer by a literal that is not
-- zero. The quotient of the smallest @Int#@ by minus one overflows, so a
-- divisor of minus one is not safe.
isSafeDivision :: Text -> [Expr] -> Bool
isSafeDivision name arguments =
  case arguments of
    [_, ExLit (LitInt _ divisor) _]
      | name `elem` ["quotInt#", "remInt#", "divInt#"] -> divisor /= 0 && divisor /= -1
      | name `elem` ["quotWord#", "remWord#"] -> divisor /= 0
    _ -> False

-- | Whether an expression only selects a value by safe tests: a case on a
-- trivial unlifted value or on a safe primitive call, with literal and
-- default alternatives, whose tails are constructor applications of
-- trivial arguments, literals, or such cases again. It runs no effect,
-- reads no memory and cannot fail.
pureSelection :: TypeEnv -> Expr -> Bool
pureSelection env expr =
  case expr of
    ExCase scrutinee caseBinder alternatives ->
      safeScrutinee scrutinee
        && not (any (isLiftedBinder env) caseBinder)
        && all selection alternatives
    _ -> False
  where
    safeScrutinee scrutinee
      | isTrivial scrutinee = isLiftedExpr env scrutinee == Just False
      | otherwise = isJust (safePrimitiveCall env scrutinee)
    selection alternative =
      case alternative of
        Alt (AltData _) _ _ _ -> False
        Alt _ [] [] rhs -> tailValue rhs
        _ -> False
    tailValue rhs =
      case rhs of
        ExLit {} -> True
        ExCase {} -> pureSelection env rhs
        _ ->
          case collectSpine rhs of
            (ExVar con, args) -> isConstructorName con && all (either (const True) isTrivial) args
            _ -> False
