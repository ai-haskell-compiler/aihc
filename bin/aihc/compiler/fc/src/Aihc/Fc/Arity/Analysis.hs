{-# LANGUAGE OverloadedStrings #-}

-- | The analysis that gives the arity type of an expression.
module Aihc.Fc.Arity.Analysis
  ( evaluateArityTypes,
    arityType,
    Arg,
    recursiveArities,
    groupArities,
    bindingArityType,
  )
where

import Aihc.Fc.Arity.Type
  ( ArityType (..),
    Cost (..),
    Env (..),
    addCost,
    addWork,
    andArityType,
    arityApp,
    arityLam,
    bindTerm,
    extendSig,
    extendType,
    floatIn,
    manifestArity,
    oneShotLocal,
    recSigs,
    safeArity,
    shadow,
    topArityType,
    trimArityType,
    typeArity,
    typeOneShots,
  )
import Aihc.Fc.Diverge (diverges)
import Aihc.Fc.Fold (isCheapPrimitive)
import Aihc.Fc.FullLaziness (sharedAtTop)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Views (collectSpine)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T

-- | Evaluate each arity type of the map. An arity type is a lazy list,
-- and the arity type of a value can refer to those of other values.
evaluateArityTypes :: Map Name ArityType -> ()
evaluateArityTypes = Map.foldr (\(AT lams) rest -> foldr (\(cost, oneShot) inner -> cost `seq` oneShot `seq` inner) () lams `seq` rest) ()

-- * The analysis

arityType :: Env -> Expr -> ArityType
arityType env expr =
  case expr of
    ExVar name -> fromMaybe topArityType (Map.lookup name (envSigs env))
    ExLit {} -> topArityType
    ExAbsurd {} -> topArityType
    ExCoercion {} -> topArityType
    ExForeignCall {} -> topArityType
    -- A newtype dictionary is a dictionary, as a constructor application
    -- is, and its method is not expanded into it. Otherwise a call in the
    -- method becomes saturated, and the inliner copies its callee into
    -- each dictionary.
    ExCast _ (CoSym (CoAxiom axiom _))
      | "$ax$Dict$" `T.isPrefixOf` nameText axiom -> topArityType
    -- A coercion has no run-time content, so it hides no lambda.
    ExCast body _ -> arityType env body
    -- A package is its payload at run time. The type of the binder that
    -- holds the package trims the result.
    ExPack _ _ body -> arityType env body
    ExTyApp function _ -> arityType env function
    ExApp function argument -> arityApp (arityType env function) (exprCost env argument)
    ExLam binder body -> arityLam env binder (arityType (shadow env (binderName binder)) body)
    ExTyLam binder body -> arityType (extendType env binder) body
    ExLet bind body ->
      floatIn
        (exprCost env (bindRhs bind))
        (arityType (extendSig env (binderName (bindBinder bind)) (arityType env (bindRhs bind))) body)
    ExUnpack typeBinder binder package body ->
      floatIn
        (exprCost env package)
        (arityType (extendSig (extendType env typeBinder) (binderName binder) (arityType env package)) body)
    -- A local group has the arities that 'recursiveArities' finds, as
    -- 'expandLocals' gives it. The manifest arities are too low when a
    -- member calls an enclosing group, as a nested loop does:
    --
    -- > liner y = let columner x = ... liner (y + 1) ... in columner 0
    --
    -- With the manifest arity of 'columner', 'liner' gets no lambda for
    -- the state token, and then 'columner' does not get one either.
    ExRec binds body ->
      floatIn
        (List.foldl' addCost IsCheap (map (exprCost env . bindRhs) binds))
        (arityType (recArities env binds) body)
    ExCase scrutinee binder (NE.toList -> alternatives) ->
      case alternatives of
        [] -> topArityType
        first : rest ->
          let inner = foldl' (\current named -> shadow current (binderName named)) env binder
              alternativeEnv alternative =
                List.foldl' shadow (List.foldl' bindTerm (List.foldl' extendType inner (altTypeBinders alternative)) (altBinders alternative)) (map binderName (altBinders alternative))
              alternativeArity alternative = arityType (alternativeEnv alternative) (altRhs alternative)
              -- An alternative that diverges takes any number of
              -- arguments, as GHC's bottoming arity type does. An
              -- expansion makes it a lambda that diverges when it is
              -- applied.
              returning alternative = not (diverges (envTypes (alternativeEnv alternative)) (envDiverging env) (altRhs alternative))
              alternativesArity = case filter returning alternatives of
                [] -> List.foldl' andArityType (alternativeArity first) (map alternativeArity rest)
                kept : others -> List.foldl' andArityType (alternativeArity kept) (map alternativeArity others)
           in -- A scrutinee that is not cheap has to be evaluated where it
              -- stands, so its work would be repeated by an expansion.
              if isCheap env scrutinee then alternativesArity else addWork alternativesArity

exprCost :: Env -> Expr -> Cost
exprCost env expr = if isCheap env expr then IsCheap else IsExpensive

-- | An expression that does no work when it is evaluated: a literal, a
-- variable, a lambda, a constructor or partial application of cheap
-- arguments, a cheap primitive call on cheap arguments, or a case or let
-- made of cheap parts. This is GHC's
-- @exprIsCheap@.
--
-- A case on a cheap scrutinee whose alternatives are all cheap does no
-- more than choose between them, so
--
-- > case name of { Nothing -> id; Just file -> showString file }
--
-- may move under a lambda: a call then chooses again, which is not work
-- that a partial application shared.
--
-- A closed computation that the full laziness pass moves to a shared
-- thunk is cheap too. That pass runs after each eta expansion of a plan,
-- so the expansion does not repeat the work. A string literal is such a
-- computation, for example in the call stack that a call gives:
--
-- > PushCallStack (unpackLatin1From "tcExprAp"# 0#) loc stack
isCheap :: Env -> Expr -> Bool
isCheap env expr =
  case expr of
    ExLit {} -> True
    ExVar {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    ExTyLam _ body -> isCheap env body
    ExCast body _ -> isCheap env body
    ExPack _ _ body -> isCheap env body
    ExTyApp body _ -> isCheap env body
    ExApp {} ->
      case collectSpine expr of
        (ExVar name, arguments)
          | nameSort name == SortDataConstructor -> all cheapArgument arguments
          | otherwise ->
              let AT lams = fromMaybe topArityType (Map.lookup name (envSigs env))
               in (length [() | Right _ <- arguments] < length lams && all cheapArgument arguments) || sharedAtTop (envTypes env) expr
        _ -> sharedAtTop (envTypes env) expr
    -- A primitive call that does one machine operation on cheap
    -- arguments costs no more to repeat than to share.
    ExForeignCall call [] arguments ->
      any isCheapPrimitive (calledPrimitive call)
        && all (isCheap env) arguments
    ExLet bind body ->
      isCheap env (bindRhs bind)
        && isCheap (extendSig env (binderName (bindBinder bind)) (arityType env (bindRhs bind))) body
    ExUnpack typeBinder binder package body ->
      isCheap env package
        && isCheap (extendSig (extendType env typeBinder) (binderName binder) (arityType env package)) body
    ExRec binds body ->
      let inner = recSigs env binds
       in all (isCheap inner . bindRhs) binds && isCheap inner body
    ExCase scrutinee binder (NE.toList -> alternatives) ->
      isCheap env scrutinee && all cheapAlternative alternatives
      where
        inner = foldl' (\current named -> shadow current (binderName named)) env binder
        cheapAlternative alternative =
          isCheap
            (List.foldl' shadow (List.foldl' bindTerm (List.foldl' extendType inner (altTypeBinders alternative)) (altBinders alternative)) (map binderName (altBinders alternative)))
            (altRhs alternative)
    _ -> False
  where
    cheapArgument = either (const True) (isCheap env)

type Arg = Either Type Expr

-- | Bring a local recursive group into scope with the arities that
-- 'recursiveArities' finds for its members.
recArities :: Env -> [Bind] -> Env
recArities env binds =
  List.foldl' (\current (name, at) -> extendSig current name at) recursive (Map.toList (recursiveArities recursive binds))
  where
    recursive = List.foldl' bindTerm env (map bindBinder binds)

-- | The arity type of each member of a local recursive group, as GHC's
-- @findRhsArity@ finds it. A call of a member inside the group is cheap
-- when it is short of the arity of that member, so the arity of a member
-- depends on the arities of the group. The iteration starts from the
-- guess that every member has the arity of its type, and lowers each
-- guess to what its right side supports under the current guesses. The
-- guesses only fall, so the iteration ends. A loop that @foldr@ builds
-- for a fold with a function result has the shape
--
-- > go = λx. step x (go (next x))
--
-- where @step@ takes one argument more. The call of @go@ is a partial
-- application under the guess of two, so the right side has arity two
-- and the guess holds. Without the guess the call is unknown work and
-- the loop stays at one argument, which builds a closure on each step.
--
-- A member never falls below the lambdas it shows. The arity type of a
-- member is that number of cheap lambdas, which is what the expanded
-- member is.
recursiveArities :: Env -> [Bind] -> Map Name ArityType
recursiveArities env binds =
  groupArities env [(binderName (bindBinder bind), binderType (bindBinder bind), bindRhs bind) | bind <- binds] (\current name ty rhs -> safeArity (oneShotLocal current name rhs (trimArityType current ty (arityType current rhs))))

-- | The arity types of a recursive group, given as names, types and right
-- sides, by the iteration of 'recursiveArities'. The last argument gives
-- the arity that a right side supports under the current guesses.
groupArities :: Env -> [(Name, Type, Expr)] -> (Env -> Name -> Type -> Expr -> Int) -> Map Name ArityType
groupArities env members supported = loop (0 :: Int) (Map.fromList [(name, typeArity env ty) | (name, ty, _) <- members])
  where
    bound = 1 + sum [typeArity env ty | (_, ty, _) <- members]
    loop iteration guesses
      | iteration > bound = signatures (Map.fromList [(name, manifestArity env rhs) | (name, _, rhs) <- members])
      | next == guesses = signatures guesses
      | otherwise = loop (iteration + 1) next
      where
        current = List.foldl' (\inner (name, at) -> extendSig inner name at) env (Map.toList (signatures guesses))
        next = Map.fromList [(name, settle guesses name rhs (supported current name ty rhs)) | (name, ty, rhs) <- members]
    settle guesses name rhs found =
      max (manifestArity env rhs) (min found (Map.findWithDefault 0 name guesses))
    signatures guesses =
      Map.fromList
        [ (name, AT [(IsCheap, oneShot) | oneShot <- take n (typeOneShots env ty)])
        | (name, ty, _) <- members,
          let n = Map.findWithDefault 0 name guesses
        ]

-- | The arity type of a local binding, cut down to what its type can
-- expose.
bindingArityType :: Env -> Binder -> Expr -> ArityType
bindingArityType env binder rhs = oneShotLocal env (binderName binder) rhs (trimArityType env (binderType binder) (arityType env rhs))
