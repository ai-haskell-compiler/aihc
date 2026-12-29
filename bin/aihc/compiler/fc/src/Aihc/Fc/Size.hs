{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The size of System FC code, as the optimizer measures it.
--
-- The size follows the lowered code, not the tree. A type, a coercion, and
-- a type application have no size. The GRIN CPS conversion copies a small
-- continuation of a case in bind position into each of its alternatives,
-- and it puts a large one in a join point that each alternative calls.
-- A case whose scrutinee has several tail leaves therefore counts its
-- alternatives once for each leaf, or once with a join call for each
-- leaf, and the body of a strict let does the same for the leaves of its
-- right-hand side. A case of a case is then not free, and the inliner's
-- growth is the growth of the object.
--
-- The rewrites of the simplifier that compare the forms of a case of a
-- case ('exprSize') count each continuation once for each leaf, also a
-- large one: their size rules depend on that count. The inliner and the
-- program size ('inlineSize') count a large continuation once, as the
-- CPS conversion makes it. Otherwise a chain of strict lets whose
-- right-hand sides have several leaves has a size that grows as a
-- product, far above the size of its code, and the limits of the
-- inliner stop working.
module Aihc.Fc.Size
  ( programSize,
    exprSize,
    exprSizeAtMost,
    exprSizeWith,
    inlineSize,
    inlineSizeWith,
    Known (..),
    tailLeaves,
    tailLeavesWith,
    inlineTailLeaves,
    inlineTailLeavesWith,
    sharesContinuation,
    continuationCopies,
    continuationSize,
    isStrictBinder,
    isLiftedBinder,
    isLiftedType,
    isLiftedExpr,
    isLiftedRepresentation,
    isManifestLifted,
    liftedCoercionOperand,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv, exprTypeUnreduced, extendBinder, reduceType, repOf, typeEnvFromProgram)
import Aihc.Resolve (PackageId (..))
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set

-- | How a size counts the continuation of a case in bind position after
-- several tail leaves.
data Model
  = -- | Once for each leaf.
    CopiedContinuations
  | -- | Once for each leaf, or once with a join call for each leaf when the
    -- CPS conversion shares it. See 'continuationSize'.
    SharedContinuations

-- | The size of a program: the sum of the sizes of its value bodies, plus
-- one for each value. See 'inlineSize'.
programSize :: PackageId -> Program -> Int
programSize primPackage program =
  sum [1 + inlineSize env (valBody declaration) | DeclVal declaration <- programDecls program]
  where
    env = typeEnvFromProgram primPackage program

-- | The number of nodes of an expression that reach the lowered code, as
-- the size rules of the case of a case count them. A type, a coercion,
-- and a type application have no size.
--
-- A case whose scrutinee has several tail leaves counts its alternatives
-- once for each leaf, and the body of a strict let counts once for each
-- leaf of its right-hand side. The size of a case of a case then shows
-- the copies of the continuation, and the size rules of the simplifier
-- choose between the copies and a join point with it. The environment
-- gives the kinds of the type variables in scope, which decide whether a
-- let is strict.
exprSize :: TypeEnv -> Expr -> Int
exprSize env = exprSizeWith env Map.empty

-- | Whether 'exprSize' of an expression is at most the given limit.
-- The walk stops when the size is more than the limit, so its cost
-- depends on the limit and not on the size of the expression. The size
-- of an expression is at least the sum of the sizes of its parts, so a
-- part that passes the rest of the limit makes the whole pass it too.
exprSizeAtMost :: TypeEnv -> Int -> Expr -> Bool
exprSizeAtMost env limit expr = isJust (boundedSize env limit expr)

-- | 'exprSize' of an expression when it is at most the given limit, and
-- Nothing when it is more. See 'exprSizeAtMost'.
boundedSize :: TypeEnv -> Int -> Expr -> Maybe Int
boundedSize env0 limit0 expr0 = go env0 limit0 expr0
  where
    go env limit expr
      | limit < 0 = Nothing
      | otherwise = node env limit expr >>= \size -> if size <= limit then Just size else Nothing
    -- The sizes of the parts, each within what the parts before it leave
    -- of the limit.
    parts env limit = loop 0
      where
        loop !total pending =
          case pending of
            [] -> Just total
            part : rest -> go env (limit - total) part >>= \size -> loop (total + size) rest
    node env limit expr =
      case expr of
        ExVar {} -> Just 1
        ExLit {} -> Just 1
        ExCoercion {} -> Just 1
        ExApp function argument -> (1 +) <$> parts env (limit - 1) [function, argument]
        ExTyApp function _ -> go env limit function
        ExLam _ body -> (1 +) <$> go env (limit - 1) body
        ExTyLam binder body -> go (extendBinder env binder) limit body
        ExLet bind body -> letNode env env limit (bindBinder bind) (bindRhs bind) body
        ExUnpack typeBinder binder package body -> letNode env (extendBinder env typeBinder) limit binder package body
        ExRec binds body -> (1 +) <$> parts env (limit - 1) (map bindRhs binds <> [body])
        ExCase scrutinee _ alternatives -> do
          scrutineeSize <- go env limit scrutinee
          let alternativeSize rest alternative = (1 +) <$> go (List.foldl' extendBinder env (altTypeBinders alternative)) (rest - 1) (altRhs alternative)
              alternativesSize !total pending =
                case pending of
                  [] -> Just total
                  alternative : rest -> alternativeSize (limit - scrutineeSize - total) alternative >>= \size -> alternativesSize (total + size) rest
          continuationSize' <- alternativesSize 0 (NE.toList alternatives)
          Just (scrutineeSize + saturatingProduct (tailLeaves env scrutinee) continuationSize')
        ExAbsurd scrutinee _ -> (1 +) <$> go env (limit - 1) scrutinee
        ExCast body _ -> go env limit body
        ExPack _ _ payload -> go env limit payload
        ExForeignCall _ _ arguments -> (1 +) <$> parts env (limit - 1) arguments
    -- A let, or the let that an unpack is at run time. The first
    -- environment is that of the right-hand side. The second one is that
    -- of the binder and the body.
    letNode env inner limit binder rhs body
      | isStrictBinder inner binder = do
          rhsSize <- go env (limit - 1) rhs
          bodySize <- go inner (limit - 1 - rhsSize) body
          Just (1 + rhsSize + saturatingProduct (tailLeaves env rhs) bodySize)
      | otherwise = do
          rhsSize <- go env (limit - 1) rhs
          bodySize <- go inner (limit - 1 - rhsSize) body
          Just (1 + rhsSize + bodySize)

-- | The number of nodes of an expression in the lowered code, as the
-- inliner counts them. The GRIN CPS conversion copies a small
-- continuation of a case in bind position into each of its alternatives,
-- and shares a large one in a join point. A case whose scrutinee has
-- several tail leaves therefore counts its alternatives once for each
-- leaf, or once with a join call for each leaf, and the body of a strict
-- let does the same for the leaves of its right-hand side. See
-- 'continuationSize'.
inlineSize :: TypeEnv -> Expr -> Int
inlineSize env = inlineSizeWith env Map.empty

-- | What a variable is known to hold: a constructor or a literal, and
-- for each field of the constructor what it holds in turn, when that is
-- known.
data Known = Known !AltCon [Maybe Known]
  deriving (Eq, Ord)

-- | The size of an expression in which some cases are already decided:
-- a case on a variable the map knows selects the alternative of its
-- constructor, or else the default one, and counts that alternative
-- alone, with no case and no other alternative. Inside the alternative
-- the case binder and the field binders are known as well, so a case on
-- a field is decided in turn. This is what a copy of a body costs at a
-- site that gives a known constructor to a parameter the body
-- scrutinises, without the copy.
exprSizeWith :: TypeEnv -> Map Name Known -> Expr -> Int
exprSizeWith = sizeWith CopiedContinuations

-- | 'inlineSize' with some cases decided, as in 'exprSizeWith'.
inlineSizeWith :: TypeEnv -> Map Name Known -> Expr -> Int
inlineSizeWith = sizeWith SharedContinuations

sizeWith :: Model -> TypeEnv -> Map Name Known -> Expr -> Int
sizeWith model = go
  where
    continuation leaves rest size =
      case model of
        CopiedContinuations -> saturatingProduct leaves size
        SharedContinuations -> continuationSize leaves rest size
    leavesOf = leavesWith model
    go env known expr = min sizeCap (node env known expr)
    node env known expr =
      case expr of
        ExVar {} -> 1
        ExLit {} -> 1
        ExCoercion {} -> 1
        ExApp function argument -> 1 + go env known function + go env known argument
        ExTyApp function _ -> go env known function
        ExLam _ body -> 1 + go env known body
        ExTyLam binder body -> go (extendBinder env binder) known body
        ExLet bind body -> letNode env env known (bindBinder bind) (bindRhs bind) body
        ExUnpack typeBinder binder package body -> letNode env (extendBinder env typeBinder) known binder package body
        ExRec binds body -> 1 + sum (map (go env known . bindRhs) binds) + go env known body
        ExCase scrutinee binder alternatives
          | Just (alternative, known') <- selected known scrutinee binder alternatives -> altSize env known' alternative
          | otherwise ->
              go env known scrutinee + continuation (leavesOf env known scrutinee) (map altRhs (NE.toList alternatives)) (sum [1 + altSize env known alternative | alternative <- NE.toList alternatives])
        ExAbsurd scrutinee _ -> 1 + go env known scrutinee
        ExCast body _ -> go env known body
        ExPack _ _ payload -> go env known payload
        ExForeignCall _ _ arguments -> 1 + sum (map (go env known) arguments)
    -- A let, or the let that an unpack is at run time. The first
    -- environment is that of the right-hand side. The second one is that
    -- of the binder and the body.
    letNode env inner known binder rhs body
      | isStrictBinder inner binder = 1 + go env known rhs + continuation (leavesOf env known rhs) [body] (go inner known body)
      | otherwise = 1 + go env known rhs + go inner known body
    altSize env known alternative = go (List.foldl' extendBinder env (altTypeBinders alternative)) known (altRhs alternative)

-- | The alternative a known scrutinee selects, when the map knows the
-- scrutinee: the alternative of its constructor, or else the default
-- one, with the map extended by what the case binder and the field
-- binders of that alternative hold.
selected :: Map Name Known -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> Maybe (Alt, Map Name Known)
selected known scrutinee binder alternatives = do
  name <- scrutineeVariable scrutinee
  value@(Known con fields) <- Map.lookup name known
  alternative <-
    case [alternative | alternative <- NE.toList alternatives, altCon alternative == con] of
      alternative : _ -> Just alternative
      [] -> case [alternative | alternative <- NE.toList alternatives, altCon alternative == AltDefault] of
        alternative : _ -> Just alternative
        [] -> Nothing
  let withBinder = maybe known (\named -> Map.insert (binderName named) value known) binder
      withFields
        | altCon alternative == con =
            List.foldl' (\acc (field, held) -> maybe acc (\value' -> Map.insert (binderName field) value' acc) held) withBinder (zip (altBinders alternative) fields)
        | otherwise = withBinder
  pure (alternative, withFields)

-- | The variable a scrutinee reads, under its casts.
scrutineeVariable :: Expr -> Maybe Name
scrutineeVariable expr =
  case expr of
    ExVar name -> Just name
    ExCast body _ -> scrutineeVariable body
    ExPack _ _ payload -> scrutineeVariable payload
    _ -> Nothing

-- | The number of paths through the tail of an expression, as
-- 'exprSize' counts them: one for a value or a call, the sum over the
-- alternatives of a case, and the product of the right-hand side and the
-- body of a strict let.
tailLeaves :: TypeEnv -> Expr -> Int
tailLeaves env = tailLeavesWith env Map.empty

-- | 'tailLeaves' with some cases decided, as in 'exprSizeWith'.
tailLeavesWith :: TypeEnv -> Map Name Known -> Expr -> Int
tailLeavesWith = leavesWith CopiedContinuations

-- | The number of paths through the tail of an expression, as
-- 'inlineSize' counts them: as 'tailLeaves', but the body of a strict let
-- that the CPS conversion shares counts its leaves once. See
-- 'continuationCopies'.
inlineTailLeaves :: TypeEnv -> Expr -> Int
inlineTailLeaves env = inlineTailLeavesWith env Map.empty

-- | 'inlineTailLeaves' with some cases decided, as in 'exprSizeWith'.
inlineTailLeavesWith :: TypeEnv -> Map Name Known -> Expr -> Int
inlineTailLeavesWith = leavesWith SharedContinuations

leavesWith :: Model -> TypeEnv -> Map Name Known -> Expr -> Int
leavesWith model = go
  where
    go env known expr = min sizeCap (node env known expr)
    node env known expr =
      case expr of
        ExCase scrutinee binder alternatives
          | Just (alternative, known') <- selected known scrutinee binder alternatives -> altLeaves env known' alternative
          | otherwise -> max 1 (sum [altLeaves env known alternative | alternative <- NE.toList alternatives])
        ExLet bind body -> letLeaves env env known (bindBinder bind) (bindRhs bind) body
        ExUnpack typeBinder binder package body -> letLeaves env (extendBinder env typeBinder) known binder package body
        ExRec _ body -> go env known body
        ExCast body _ -> go env known body
        ExPack _ _ payload -> go env known payload
        ExTyLam binder body -> go (extendBinder env binder) known body
        _ -> 1
    altLeaves env known alternative = go (List.foldl' extendBinder env (altTypeBinders alternative)) known (altRhs alternative)
    -- A let, or the let that an unpack is at run time. The first
    -- environment is that of the right-hand side. The second one is that
    -- of the binder and the body.
    letLeaves env inner known binder rhs body
      | isStrictBinder inner binder = saturatingProduct (copies (go env known rhs) [body]) (go inner known body)
      | otherwise = go inner known body
    copies leaves rest =
      case model of
        CopiedContinuations -> leaves
        SharedContinuations -> continuationCopies leaves rest

-- | The size of the GRIN call of the join point that the CPS conversion
-- makes for a shared continuation, when the continuation is too large
-- for 'continuationShape' to count its captures: the call, a typical
-- number of captured values, and the result.
largeJoinCallSize :: Int
largeJoinCallSize = 8

-- | The largest continuation whose captured values 'continuationShape'
-- counts. The CPS conversion shares a larger one unless it captures
-- almost every value it uses.
shapeLimit :: Int
shapeLimit = 64

-- | The size of the GRIN call of the join point that shares a
-- continuation after the given number of tail leaves, when the CPS
-- conversion shares it. It shares the continuation when the copies that
-- the other leaves need cost more than the join calls. A join call
-- passes the captured values and the result. See @transformTail@ in
-- "Aihc.Grin.Cps".
sharedJoinCall :: Int -> [Expr] -> Maybe Int
sharedJoinCall leaves continuation
  | leaves <= 1 = Nothing
  | otherwise =
      case continuationShape continuation of
        Nothing -> Just largeJoinCallSize
        Just (nodes, captures)
          | (leaves - 1) * nodes > leaves * call -> Just call
          | otherwise -> Nothing
          where
            call = 2 + captures

-- | Whether the CPS conversion shares a continuation, the given
-- expressions, after the given number of tail leaves. See
-- 'sharedJoinCall'.
sharesContinuation :: Int -> [Expr] -> Bool
sharesContinuation leaves continuation = isJust (sharedJoinCall leaves continuation)

-- | How many times the code has a continuation after the given number
-- of tail leaves: once for each leaf, or once when the CPS conversion
-- shares it.
continuationCopies :: Int -> [Expr] -> Int
continuationCopies leaves continuation
  | sharesContinuation leaves continuation = 1
  | otherwise = leaves

-- | The size of a continuation of the given size after the given number
-- of tail leaves: a copy for each leaf, or one shared copy and a join call
-- for each leaf.
continuationSize :: Int -> [Expr] -> Int -> Int
continuationSize leaves continuation size =
  case sharedJoinCall leaves continuation of
    Just call -> min sizeCap (size + saturatingProduct leaves call)
    Nothing -> saturatingProduct leaves size

-- | The largest size and the largest number of tail leaves that the
-- measures give. A size is a product of the leaves of nested cases, so
-- it grows exponentially with the depth of the nesting. Without a cap,
-- the product passes the range of 'Int' and wraps to a small or negative
-- number. A pass then takes a huge copy as a cheap one.
--
-- The value is 2 to the power of 40. It is a literal because each step of
-- a measure reads it, and the compiler does not compute a power: the
-- power stays a thunk, and each read then goes through an indirection.
sizeCap :: Int
sizeCap = 1099511627776

-- | The product of two measures, at most 'sizeCap'. Each measure is at
-- most 'sizeCap', so the test before the product prevents the overflow.
saturatingProduct :: Int -> Int -> Int
saturatingProduct left right
  | left <= 0 || right <= 0 = left * right
  | left > sizeCap `quot` right = sizeCap
  | otherwise = min sizeCap (left * right)

-- | The number of nodes of a continuation and the number of local
-- values it captures: the local variables that it uses and does not
-- bind. Nothing when the continuation has more than 'shapeLimit' nodes:
-- the walk stops there, so its cost does not depend on the size of the
-- continuation. A binder anywhere in the continuation counts as bound in
-- all of it.
continuationShape :: [Expr] -> Maybe (Int, Int)
continuationShape = go 0 Set.empty Set.empty
  where
    go :: Int -> Set Name -> Set Name -> [Expr] -> Maybe (Int, Int)
    go !count used bound pending
      | count > shapeLimit = Nothing
      | otherwise =
          case pending of
            [] -> Just (count, Set.size (used `Set.difference` bound))
            expr : rest ->
              case expr of
                ExVar name
                  | OriginLocal {} <- nameOrigin name -> go (count + 1) (Set.insert name used) bound rest
                ExApp function argument -> go (count + 1) used bound (function : argument : rest)
                ExTyApp function _ -> go count used bound (function : rest)
                ExLam binder body -> go (count + 1) used (Set.insert (binderName binder) bound) (body : rest)
                ExTyLam _ body -> go count used bound (body : rest)
                ExLet bind body -> go (count + 1) used (Set.insert (binderName (bindBinder bind)) bound) (bindRhs bind : body : rest)
                ExRec binds body -> go (count + 1) used (foldr (Set.insert . binderName . bindBinder) bound binds) (map bindRhs binds <> (body : rest))
                ExCase scrutinee binder alternatives ->
                  go
                    (count + 1)
                    used
                    (foldr Set.insert bound (map binderName (maybe [] pure binder <> concatMap altBinders (NE.toList alternatives))))
                    (scrutinee : map altRhs (NE.toList alternatives) <> rest)
                ExAbsurd scrutinee _ -> go (count + 1) used bound (scrutinee : rest)
                ExCast body _ -> go count used bound (body : rest)
                ExPack _ _ payload -> go count used bound (payload : rest)
                ExUnpack _ binder package body -> go (count + 1) used (Set.insert (binderName binder) bound) (package : body : rest)
                ExForeignCall _ _ arguments -> go (count + 1) used bound (arguments <> rest)
                _ -> go (count + 1) used bound rest

-- | A binder that a let evaluates before its body: one whose type is not
-- lifted.
-- | A binder whose type is known to be unlifted: a let of such a binder
-- evaluates its right-hand side before its body. A binder whose
-- representation is not known, such as one of a type variable, is not
-- strict: its value can be a thunk once the variable is instantiated.
isStrictBinder :: TypeEnv -> Binder -> Bool
isStrictBinder env binder =
  case repOf env (binderType binder) of
    Nothing -> False
    Just representation -> not (isLiftedRepresentation env representation)

-- | A binder whose type is lifted: a let of such a binder allocates a
-- thunk and evaluates nothing before its body.
isLiftedBinder :: TypeEnv -> Binder -> Bool
isLiftedBinder env = isLiftedType env . binderType

-- | A type whose values are lifted: such a value can be a thunk.
isLiftedType :: TypeEnv -> Type -> Bool
isLiftedType env ty = maybe False (isLiftedRepresentation env) (repOf env ty)

-- | Whether the type of an expression is lifted, or 'Nothing' when the type
-- is not known.
isLiftedExpr :: TypeEnv -> Expr -> Maybe Bool
isLiftedExpr env expr = isLiftedType env <$> exprTypeUnreduced env expr

-- | Whether a representation is the lifted one without a reduction.
--
-- @LiftedRep@ of @GHC.Types@ is the lifted representation, and the synonym,
-- when the program has it, reduces to @BoxedRep Lifted@. Most binders have
-- this representation, so most tests need no reduction.
isManifestLifted :: Type -> Bool
isManifestLifted representation =
  case representation of
    TyCon name -> nameText name == "LiftedRep" && fromGhcTypes name
    TyApp (TyCon boxed) (TyCon levity) ->
      nameText boxed == "BoxedRep" && nameText levity == "Lifted" && fromGhcTypes boxed && fromGhcTypes levity
    _ -> False
  where
    fromGhcTypes name =
      case nameOrigin name of
        OriginTop _ moduleName -> moduleName == "GHC.Types"
        OriginLocal {} -> False

-- | The operand of an @unsafeCoerce#@ between two lifted types. Such a
-- coercion is the same pointer as its operand, as a cast is: a case on
-- the coercion evaluates the operand, and the coercion of a value is a
-- value.
liftedCoercionOperand :: Expr -> Maybe Expr
liftedCoercionOperand expr =
  case expr of
    ExForeignCall call [sourceRep, targetRep, _, _] [operand]
      | foreignCallConvention call == Prim,
        nameText (foreignCallName call) == "unsafeCoerce#",
        isManifestLifted sourceRep,
        isManifestLifted targetRep ->
          Just operand
    _ -> Nothing

-- | Whether a representation is the lifted one, after its synonyms and
-- families reduce.
isLiftedRepresentation :: TypeEnv -> Type -> Bool
isLiftedRepresentation env representation = isManifestLifted representation || reducedLifted
  where
    reducedLifted = case reduceType env representation of
      TyCon name -> nameText name == "LiftedRep"
      TyApp (TyCon boxed) (TyCon levity) ->
        nameText boxed == "BoxedRep" && nameText levity == "Lifted"
      _ -> False
