-- | The evaluation that a strict field needs. A pass that moves an
-- application of a constructor with a strict field away from the code
-- that evaluates the argument uses this module to evaluate the argument
-- again.
module Aihc.Fc.StrictField
  ( evaluateStrictFieldNames,
    strictFieldNames,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), exprType)
import Aihc.Fc.Views (collectSpine, isConstructorName)
import Data.Either (rights)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | Evaluate, at the start of an expression, each selected name that the
-- expression gives to a lifted strict field and does not evaluate first.
-- A function evaluates the names at the start of its body, so that it
-- stays a function.
--
-- A strict field must get a value. Code can evaluate a variable, and
-- then give it to a strict field:
--
-- > let! _ = x; f (Box x)
--
-- A rewrite that moves the application away from the strict let must
-- keep that fact: a join point that takes @x@ as a parameter, a shared
-- thunk for a closed application of a top-level @x@, or a new top-level
-- function for a diverging call (see 'Aihc.Fc.Diverge.floatBottoms').
-- The moved code then
-- evaluates the name again. The original code evaluated the name before
-- the application in each run, so the moved code evaluates nothing new.
evaluateStrictFieldNames :: TypeEnv -> (Name -> Bool) -> Expr -> Expr
evaluateStrictFieldNames env selected expr = underBinders expr
  where
    names = Set.toAscList (strictFieldNames env selected expr)
    underBinders current =
      case current of
        ExLam binder body -> ExLam binder (underBinders body)
        ExTyLam binder body -> ExTyLam binder (underBinders body)
        ExCast body proof | isLambda (snd (splitTypeLambdas body)) -> ExCast (underBinders body) proof
        _ -> foldr (\name body -> ExCase (ExVar name) Nothing (Alt AltDefault [] [] body NE.:| [])) current names
    splitTypeLambdas current =
      case current of
        ExTyLam binder body -> let (binders, inner) = splitTypeLambdas body in (binder : binders, inner)
        ExCast body _ -> splitTypeLambdas body
        _ -> ([] :: [Binder], current)
    isLambda current =
      case current of
        ExLam {} -> True
        _ -> False

-- | The selected names that an expression gives to a lifted strict field
-- at a point where the expression did not evaluate them.
strictFieldNames :: TypeEnv -> (Name -> Bool) -> Expr -> Set Name
strictFieldNames env selected = go Set.empty
  where
    go evaluated expr =
      case expr of
        ExLam _ body -> go evaluated body
        ExTyLam _ body -> go evaluated body
        ExTyApp function _ -> go evaluated function
        ExCast body _ -> go evaluated body
        ExAbsurd body _ -> go evaluated body
        ExLet bind body -> go evaluated (bindRhs bind) <> go evaluated body
        ExRec binds body -> foldMap (go evaluated . bindRhs) binds <> go evaluated body
        ExCase scrutinee _ alternatives ->
          let inner = maybe evaluated (`Set.insert` evaluated) (variable scrutinee)
           in go evaluated scrutinee <> foldMap (go inner . altRhs) alternatives
        ExForeignCall _ _ arguments -> foldMap (go evaluated) arguments
        ExApp {} ->
          let (headExpr, arguments) = collectSpine expr
              values = rights arguments
              strict = case headExpr of
                ExVar name | isConstructorName name -> Map.findWithDefault [] name (teConStrictFields env)
                _ -> []
              fields =
                Set.fromList
                  [ name
                  | (position, argument) <- zip [0 :: Int ..] values,
                    position `elem` strict,
                    Just name <- [variable argument],
                    selected name,
                    Set.notMember name evaluated,
                    maybe False (isLiftedType env) (exprType env (ExVar name))
                  ]
           in fields <> go evaluated headExpr <> foldMap (go evaluated) values
        _ -> Set.empty
    -- A variable under casts and type applications.
    variable expr =
      case expr of
        ExCast body _ -> variable body
        ExTyApp body _ -> variable body
        ExVar name | not (isConstructorName name) -> Just name
        _ -> Nothing
