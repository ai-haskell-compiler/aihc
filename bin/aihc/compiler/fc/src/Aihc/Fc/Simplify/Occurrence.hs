{-# LANGUAGE ViewPatterns #-}

-- | How an expression uses a variable: the number and the place of its
-- occurrences.
module Aihc.Fc.Simplify.Occurrence
  ( unused,
    usedInCoercion,
    onlyCalled,
    onlyCalledWith,
    saturatedCalls,
    useCounts,
    Occurrences (..),
    occurrences,
    occurrencesUnder,
    exprBindsName,
    exprBinderNames,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression, foldlSubexpressions)
import Aihc.Fc.TypeOf (TypeEnv (..), canBeEquality)
import Aihc.Fc.Views (coercionVariables)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | Whether the name occurs nowhere in the expression: 'occurrences'
-- counts none. The walk stops at the first occurrence.
unused :: Name -> Expr -> Bool
unused name = not . occurs
  where
    occurs expr =
      case expr of
        ExVar var -> var == name
        ExCast body coercion -> occurs body || coercionMentions name coercion
        ExCoercion coercion -> coercionMentions name coercion
        _ -> anySubexpression occurs expr

-- | Whether the binder occurs in a coercion of the expression.
--
-- A coercion variable has an equality type. Nearly all binders have
-- another type, and the function then does not walk the expression.
usedInCoercion :: TypeEnv -> Binder -> Expr -> Bool
usedInCoercion env binder scope = canBeEquality env (binderType binder) && go scope
  where
    name = binderName binder
    go expr =
      case expr of
        ExCast body coercion -> go body || coercionMentions name coercion
        ExCoercion coercion -> coercionMentions name coercion
        _ -> anySubexpression go expr

-- | Whether the name occurs in the expression, and each occurrence is
-- the head of a call with at least one value argument.
--
-- One walk answers the question, and it stops at the first occurrence
-- that is not such a call. An occurrence in a coercion is not a call.
onlyCalled :: Name -> Expr -> Bool
onlyCalled = onlyCalledWith 1

-- | 'onlyCalled', where each call has at least the given number of value
-- arguments. The number is not zero.
onlyCalledWith :: Int -> Name -> Expr -> Bool
onlyCalledWith arity name expr = go NoCall expr == SomeCalls
  where
    go :: CallUses -> Expr -> CallUses
    go uses current = spine uses 0 current
    spine :: CallUses -> Int -> Expr -> CallUses
    spine uses !values current
      | uses == OtherUse = OtherUse
      | otherwise =
          case current of
            ExApp function argument -> spine (go uses argument) (values + 1) function
            ExTyApp function _ -> spine uses values function
            ExCast body coercion -> spine (inCoercion uses coercion) values body
            -- A package is not a function. A name under it is not the
            -- head of a call.
            ExPack _ _ payload -> go uses payload
            ExVar var
              | var /= name -> uses
              | values >= arity -> SomeCalls
              | otherwise -> OtherUse
            ExCoercion coercion -> inCoercion uses coercion
            _ -> foldlSubexpressions go uses current
    inCoercion uses coercion
      | coercionMentions name coercion = OtherUse
      | otherwise = uses

-- | The uses of a name that 'onlyCalled' has found so far.
data CallUses
  = -- | No use.
    NoCall
  | -- | Only calls with enough value arguments.
    SomeCalls
  | -- | A use that is not such a call.
    OtherUse
  deriving (Eq)

-- | How many occurrences of the name stand in the head of an application
-- that gives it at least the given number of value arguments.
saturatedCalls :: Name -> Int -> Expr -> Int
saturatedCalls name arity = go 0
  where
    -- The walk adds to one count, and walks an application spine through
    -- its casts without a list of its arguments. It counts the value
    -- arguments of the spine on the way to the head.
    go :: Int -> Expr -> Int
    go !count expr = spine count 0 expr
    spine :: Int -> Int -> Expr -> Int
    spine !count !values expr =
      case expr of
        ExApp function argument -> spine (go count argument) (values + 1) function
        ExTyApp function _ -> spine count values function
        ExCast body _ -> spine count values body
        -- A package is not a function. A name under it is not the head
        -- of a call.
        ExPack _ _ payload -> go count payload
        ExVar var
          | var == name && values >= arity -> count + 1
          | otherwise -> count
        _ -> foldlSubexpressions go count expr

-- | The number of uses of each of the given names in an expression. As
-- 'exprMentionsAny' does, the walk reads names only, and a binder hides
-- no name.
useCounts :: Set Name -> Expr -> MonoidMap Name (Sum Int)
useCounts names
  | Set.null names = const MonoidMap.empty
  | otherwise = go MonoidMap.empty
  where
    go !counts expr =
      case expr of
        ExVar name
          | Set.member name names -> MonoidMap.adjust (+ 1) name counts
          | otherwise -> counts
        _ -> foldlSubexpressions go counts expr

-- * Occurrences

-- | How often a name occurs, and whether an occurrence sits under a lambda
-- or inside a recursive binding.
data Occurrences = Occurrences !Int !Bool

instance Semigroup Occurrences where
  Occurrences count1 repeated1 <> Occurrences count2 repeated2 =
    Occurrences (count1 + count2) (repeated1 || repeated2)

instance Monoid Occurrences where
  mempty = Occurrences 0 False

occurrences :: Name -> Expr -> Occurrences
occurrences = occurrencesUnder False 0 False

-- | The occurrences of a name in an expression whose result receives the
-- given number of arguments from every use, where the first lambda of
-- its binding has been passed when the flag says so. A leading lambda
-- inside the first one that still has a credit is entered at most once
-- per call, so a use under it is not repeated. The leading lambdas are
-- the ones on the path through type lambdas, casts, the body of a let or
-- a recursive group, and the alternatives of a case.
-- Stop at two uses when only zero and one can change the decision.
occurrencesUnder :: Bool -> Int -> Bool -> Name -> Expr -> Occurrences
occurrencesUnder bounded credit0 inside0 name expr0 =
  case go credit0 inside0 False expr0 0 False of
    Found count repeated -> Occurrences count repeated
  where
    -- The walk threads the count and the flag as two values, so a step
    -- allocates nothing. Each list of parts gets its own loop, so no step
    -- builds a closure.
    go :: Int -> Bool -> Bool -> Expr -> Int -> Bool -> Found
    go !credit !inside !repeated expr !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | otherwise = case expr of
          ExVar var -> if var == name then Found (count + 1) (seenRepeated || repeated) else Found count seenRepeated
          ExLit {} -> Found count seenRepeated
          ExApp function argument ->
            case go 0 False repeated function count seenRepeated of
              Found count' seen' -> go 0 False repeated argument count' seen'
          ExTyApp function _ -> go 0 False repeated function count seenRepeated
          ExLam _ body -> go (max 0 (credit - 1)) True (repeated || not (inside && credit > 0)) body count seenRepeated
          ExTyLam _ body -> go credit inside repeated body count seenRepeated
          ExLet bind body ->
            case go 0 False repeated (bindRhs bind) count seenRepeated of
              Found count' seen' -> go credit inside repeated body count' seen'
          ExRec binds body ->
            case binders binds count seenRepeated of
              Found count' seen' -> go credit inside repeated body count' seen'
          ExCase scrutinee _ alternatives ->
            case go 0 False repeated scrutinee count seenRepeated of
              Found count' seen' -> branches credit inside repeated (NE.toList alternatives) count' seen'
          ExAbsurd scrutinee _ -> go 0 False repeated scrutinee count seenRepeated
          ExCast body coercion ->
            case go credit inside repeated body count seenRepeated of
              Found count' seen' -> coercionUses repeated (coercionVariables coercion) count' seen'
          ExPack _ _ payload -> go credit inside repeated payload count seenRepeated
          ExUnpack _ _ package body ->
            case go 0 False repeated package count seenRepeated of
              Found count' seen' -> go credit inside repeated body count' seen'
          ExCoercion coercion -> coercionUses repeated (coercionVariables coercion) count seenRepeated
          ExForeignCall _ _ arguments -> parts repeated arguments count seenRepeated
    binders :: [Bind] -> Int -> Bool -> Found
    binders binds !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | bind : rest <- binds =
          case go 0 False True (bindRhs bind) count seenRepeated of
            Found count' seen' -> binders rest count' seen'
      | otherwise = Found count seenRepeated
    branches :: Int -> Bool -> Bool -> [Alt] -> Int -> Bool -> Found
    branches !credit inside repeated alternatives !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | alternative : rest <- alternatives =
          case go credit inside repeated (altRhs alternative) count seenRepeated of
            Found count' seen' -> branches credit inside repeated rest count' seen'
      | otherwise = Found count seenRepeated
    parts :: Bool -> [Expr] -> Int -> Bool -> Found
    parts repeated arguments !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | argument : rest <- arguments =
          case go 0 False repeated argument count seenRepeated of
            Found count' seen' -> parts repeated rest count' seen'
      | otherwise = Found count seenRepeated
    coercionUses :: Bool -> [Name] -> Int -> Bool -> Found
    coercionUses repeated variables !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | var : rest <- variables =
          if var == name
            then coercionUses repeated rest (count + 1) (seenRepeated || repeated)
            else coercionUses repeated rest count seenRepeated
      | otherwise = Found count seenRepeated

-- | The result of a walk of 'occurrencesUnder': the count and whether an
-- occurrence is under a repeated lambda.
data Found = Found !Int !Bool

-- | Whether the variables of a coercion include the name. The walk makes
-- no list of the variables.
coercionMentions :: Name -> Coercion -> Bool
coercionMentions name = go
  where
    go coercion =
      case coercion of
        CoVar var -> var == name
        CoRefl {} -> False
        CoSym inner -> go inner
        CoTrans left right -> go left || go right
        CoApp left right -> go left || go right
        CoFun left right -> go left || go right
        CoForAll _ body -> go body
        CoNth _ inner -> go inner
        CoLeft inner -> go inner
        CoRight inner -> go inner
        CoKind inner -> go inner
        CoTyConApp _ inners -> any go inners
        CoAxiom {} -> False

-- | Whether an expression has a binder with a name that the test accepts.
exprBindsName :: (Name -> Bool) -> Expr -> Bool
exprBindsName test = go
  where
    named = test . binderName
    go expr =
      case expr of
        ExVar {} -> False
        ExLit {} -> False
        ExCoercion {} -> False
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam binder body -> named binder || go body
        ExTyLam binder body -> named binder || go body
        ExLet bind body -> named (bindBinder bind) || go (bindRhs bind) || go body
        ExRec binds body -> any (\bind -> named (bindBinder bind) || go (bindRhs bind)) binds || go body
        ExCase scrutinee binder alternatives -> go scrutinee || any named binder || any alternative alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack typeBinder binder package body -> named typeBinder || named binder || go package || go body
        ExForeignCall _ _ arguments -> any go arguments
    alternative alt = any named (altTypeBinders alt) || any named (altBinders alt) || go (altRhs alt)

-- | The names of all binders of an expression.
exprBinderNames :: Expr -> Set Name
exprBinderNames = go Set.empty
  where
    named names binder = Set.insert (binderName binder) names
    go names expr =
      case expr of
        ExVar {} -> names
        ExLit {} -> names
        ExCoercion {} -> names
        ExApp function argument -> go (go names function) argument
        ExTyApp function _ -> go names function
        ExLam binder body -> go (named names binder) body
        ExTyLam binder body -> go (named names binder) body
        ExLet bind body -> go (goBind names bind) body
        ExRec binds body -> go (List.foldl' goBind names binds) body
        ExCase scrutinee binder alternatives -> List.foldl' alternative (List.foldl' named (go names scrutinee) binder) alternatives
        ExAbsurd scrutinee _ -> go names scrutinee
        ExCast body _ -> go names body
        ExPack _ _ payload -> go names payload
        ExUnpack typeBinder binder package body -> go (go (named (named names typeBinder) binder) package) body
        ExForeignCall _ _ arguments -> List.foldl' go names arguments
    goBind names bind = go (named names (bindBinder bind)) (bindRhs bind)
    alternative names alt = go (List.foldl' named (List.foldl' named names (altTypeBinders alt)) (altBinders alt)) (altRhs alt)
