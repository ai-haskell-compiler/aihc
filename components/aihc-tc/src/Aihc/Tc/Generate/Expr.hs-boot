module Aihc.Tc.Generate.Expr (checkExpr, checkRhs, inferExprAt) where

import Aihc.Tc.Syntax (Expr, Rhs, SourceSpan)
import Aihc.Tc.Constraint (WantedConstraints)
import Aihc.Tc.Monad (TcM)
import Aihc.Tc.Types (TcType)

inferExprAt :: Maybe SourceSpan -> Expr -> TcM (Expr, TcType, WantedConstraints)

checkExpr :: TcType -> Expr -> TcM (Expr, TcType, WantedConstraints)

checkRhs :: TcType -> Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
