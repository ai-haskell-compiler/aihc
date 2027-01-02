{-# LANGUAGE ViewPatterns #-}

-- | The supply of names, and the copies of a wrapper with new names.
module Aihc.Fc.WorkerWrapper.Fresh
  ( FreshM,
    fresh,
    replaceCalls,
    replaceCallsOf,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Subst (freshenExprFrom)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (traverseSubexpressions)
import Aihc.Tc.Types (Unique (..))
import Control.Monad.Trans.State.Strict (State, state)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

type FreshM = State Int

fresh :: T.Text -> FreshM Name
fresh text = state (\supply -> (Name text SortValue (OriginLocal (Unique supply)), supply + 1))

-- | Replace each occurrence of a value with a fresh copy of an expression.
replaceCalls :: Name -> Expr -> Expr -> FreshM Expr
replaceCalls name replacement = replaceCallsOf (Map.singleton name replacement)

-- | Replace each occurrence of each given value with a fresh copy of its
-- expression.
replaceCallsOf :: Map Name Expr -> Expr -> FreshM Expr
replaceCallsOf replacements = go
  where
    go expr =
      case expr of
        ExVar var
          | Just replacement <- Map.lookup var replacements -> state (`freshenExprFrom` replacement)
        _ -> traverseSubexpressions go expr
