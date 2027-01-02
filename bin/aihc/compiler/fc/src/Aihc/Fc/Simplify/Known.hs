{-# LANGUAGE ViewPatterns #-}

-- | What the simplifier knows about an argument or a result at a call.
module Aihc.Fc.Simplify.Known
  ( namedByRule,
    argumentKnown,
    tailConstructors,
    Reduction (..),
    knownArgument,
    takesArgument,
    interestingArgument,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.Arity (arityInScope)
import Aihc.Fc.Simplify.View (isCastedFunction, peelCasts)
import Aihc.Fc.Simplify.Env (Candidate (..), Guidance (..), OfferLookup (..), Scoped (..), Simpl (..), SimplFixed (..), candidateAt, isKnownConstructor, knownTop, tailsKnownIn, underLambdas)
import Aihc.Fc.Size (Known (..), exprSize)
import Aihc.Fc.Syntax
import Aihc.Fc.Views (Arg, collectSpine, functionArity, isConstructorName)
import Data.Either (rights)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

-- | Whether the left-hand side of an active rule names a value.
namedByRule :: Simpl -> Name -> Bool
namedByRule env name =
  Set.member name (spRuleNames (spFixed env)) || offerRuleNames (spOffers (spFixed env)) name

-- | The constructor or literal an argument is known to be at a site: a
-- constructor application, a literal, or a variable that names a known
-- top-level value or a local binding of a constructor application.
argumentConstructor :: Simpl -> Expr -> Maybe AltCon
argumentConstructor env argument = (\(Known con _) -> con) <$> argumentKnown env argument

-- | What an argument is known to hold at a site, with its fields: see
-- 'argumentConstructor' and 'Known'.
argumentKnown :: Simpl -> Expr -> Maybe Known
argumentKnown env = go (4 :: Int)
  where
    -- A known value is followed into its fields to a fixed depth.
    go depth argument =
      case fst (peelCasts argument) of
        ExVar name
          | isConstructorName name -> Just (Known (AltData name) [])
          | depth > 0, Just body <- knownTop env name, functionArity body == 0, isKnownConstructor (spArity (spFixed env)) body -> go (depth - 1) body
          | depth > 0, Just rhs <- Map.lookup name (scopedEntries (spLocals env)) -> go (depth - 1) rhs
          | otherwise -> Nothing
        core ->
          case collectSpine core of
            (ExVar con, args)
              | isConstructorName con ->
                  Just (Known (AltData con) [if depth > 0 then go (depth - 1) field else Nothing | Right field <- args])
              -- A call of a candidate whose every tail is the same
              -- constructor: a case on the parameter that gets it
              -- selects that alternative once the call is copied, and
              -- the call is copied there, because the case gives its
              -- copy the result discount. See 'resultDiscount'.
              | Just candidate <- candidateAt env con,
                takesArgument env con candidate args,
                Just con' <- resultConstructor env candidate ->
                  Just (Known con' [])
            (ExLit literal _, []) -> Just (Known (AltLit literal) [])
            _ -> Nothing

-- | The constructor that every tail of a candidate gives, when there is
-- one.
resultConstructor :: Simpl -> Candidate -> Maybe AltCon
resultConstructor env candidate
  | guidanceTailsKnown (candidateGuidanceOf candidate),
    Just ((con, _) : rest) <- tailConstructors env (candidateBody candidate),
    all ((== con) . fst) rest =
      Just con
  | otherwise = Nothing

-- | The constructor and the size of each tail of a body, when every tail
-- is a known constructor or a literal.
tailConstructors :: Simpl -> Expr -> Maybe [(AltCon, Int)]
tailConstructors env = go . underLambdas
  where
    go expr =
      case expr of
        ExCase _ _ (NE.toList -> alternatives) -> concat <$> mapM (go . altRhs) alternatives
        ExLet _ body -> go body
        ExUnpack _ _ _ body -> go body
        ExRec _ body -> go body
        ExCast body _ -> go body
        ExTyLam _ body -> go body
        _ -> (\con -> [(con, exprSize (spEnv env) expr)]) <$> argumentConstructor env expr

-- | How a call reduces its callee. A call reduces its callee when it gives
-- a known constructor to a parameter that the callee scrutinises. The
-- case on the parameter in the copy then selects its alternative, and when
-- the callee returns a constructor, the case of the next call on the
-- result selects its alternative too. A chain of such calls becomes
-- straight-line code with no call, no case, and no constructor in between.
data Reduction
  = NoReduction
  | -- | The argument is a local variable that holds a known constructor,
    -- such as the case binder of an alternative. The copy saves the case
    -- and no allocation.
    WeakReduction
  | -- | The argument is a constructor that the copy removes, a
    -- constructor application or an expression whose every tail is one,
    -- or a variable that names a known top-level value, such as a
    -- dictionary.
    StrongReduction
  deriving (Eq, Ord, Show)

-- | How an argument is known at a site. See 'Reduction'.
knownArgument :: Simpl -> Expr -> Reduction
knownArgument env argument =
  case fst (peelCasts argument) of
    ExVar name
      | isConstructorName name -> StrongReduction
      | Just body <- knownTop env name, isKnownConstructor (spArity (spFixed env)) body -> StrongReduction
      | Map.member name (scopedEntries (spLocals env)) || MonoidMap.nonNullKey argument (spExcluded env) -> WeakReduction
      | otherwise -> NoReduction
    core
      | tailsAreKnown env core -> StrongReduction
      | Just _ <- argumentKnown env core -> WeakReduction
      | otherwise -> NoReduction

-- | Whether every tail of an expression is a known constructor
-- application or a literal, so that a case on the expression resolves
-- in each of them.
tailsAreKnown :: Simpl -> Expr -> Bool
tailsAreKnown env = tailsKnownIn (spEnv env) (spArity (spFixed env))

-- | Whether a call gives a candidate enough arguments to inline.
--
-- A call that gives every parameter reduces to the body. A call that
-- gives fewer reduces to the lambdas that are left, with the arguments
-- bound outside them, so no work moves under a lambda that a partial
-- application shared. What the copy shows is the function value the call
-- built: @(.) f g@ becomes @λx. f (g x)@, and a caller whose result that
-- was is then a function of one more argument to the arity analysis,
-- where before it returned a partial application.
--
-- Such a call is taken only when one of its arguments is interesting: not
-- a variable, or a variable that names a known function. That is GHC's
-- rule for an unsaturated call, and it is what keeps an instance method
-- out of its own dictionary. The method helper is applied to the
-- dictionary parameters alone, @$fEqPair$c== @a $d@, and copying its body
-- into the constructor would make every case on the dictionary reduce to
-- that body, whatever its size. The size rule still decides a site that
-- this rule admits.
--
-- A call is also taken when the copy is no larger than the call, as for
-- @(.) f g@ in the continuation @cok . f@ of a parser. The partial
-- application and the lambda that replaces it hold the same arguments,
-- so the closure does not grow. In the lambda, the body sees the
-- arguments, and a call of a known function there reduces: @f x@ is then
-- not a thunk that each call of the continuation allocates. A value that
-- the left-hand side of a rewrite rule names keeps its partial calls, so
-- that the rule still matches them.
takesArgument :: Simpl -> Name -> Candidate -> [Arg] -> Bool
takesArgument env name candidate args =
  -- A function under a cast is copied only where a use casts it back,
  -- see 'castedFunction': a copy of the value elsewhere is a closure.
  not (isCastedFunction (candidateBody candidate))
    && ( count >= functionArity (candidateBody candidate)
           || (count > 0 && any interesting valueArgs)
           || (count > 0 && copySize <= callSize + 1 && not (namedByRule env name))
       )
  where
    valueArgs = rights args
    count = length valueArgs
    interesting = interestingArgument env
    -- Each argument removes one lambda from the copy. The call has the
    -- head, and one application and one argument for each argument.
    copySize = guidanceSize (candidateGuidanceOf candidate) - count
    callSize = 1 + 2 * count

-- | An argument that tells a copy of the callee something: anything but
-- a local variable, as in GHC's @interestingArg@. A variable that names
-- a known top-level function or constant counts, and so does a variable
-- that names a local function.
interestingArgument :: Simpl -> Expr -> Bool
interestingArgument env argument =
  case argument of
    ExVar name -> isJust (arityInScope env name)
    ExTyApp body _ -> interestingArgument env body
    ExCast body _ -> interestingArgument env body
    ExPack _ _ payload -> interestingArgument env payload
    _ -> True
