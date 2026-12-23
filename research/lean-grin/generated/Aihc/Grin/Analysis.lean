import Hs
import Aihc.Grin.Syntax

/-!
# The Lean translation of `Aihc.Grin.Analysis`

`aihc-lean` wrote this file from the Haskell module. Do not edit it.
Run `scripts/regenerate.sh` to write it again.
-/

set_option linter.unusedVariables false

namespace Aihc.Grin.Analysis
open Aihc.Grin.Syntax

/-- `Aihc.Grin.Analysis.freeValueVars` -/
def freeValueVars (value : GrinValue) : Hs.Set GrinVar :=
  match value with
  | .GrinVarValue var => Hs.Set.singleton var
  | .GrinGlobalValue _ => Hs.Set.empty
  | .GrinLitValue _ => Hs.Set.empty

/-- `Aihc.Grin.Analysis.freeNodeVars` -/
def freeNodeVars : GrinNode → Hs.Set GrinVar :=
  fun x => Hs.foldMap freeValueVars x.grinNodeFields

mutual
/-- `Aihc.Grin.Analysis.freeAlternativeVars` -/
def freeAlternativeVars (binder : GrinVar) (alternative : GrinAlt) : Hs.Set GrinVar :=
  Hs.Set.difference
    (freeExprVars alternative.grinAltRhs)
    (Hs.Set.fromList (binder :: alternative.grinAltBinders))
termination_by (sizeOf alternative, 0)
decreasing_by cases alternative; hs_decreasing

/-- `Aihc.Grin.Analysis.freeExprVars` -/
def freeExprVars (expression : GrinExpr) : Hs.Set GrinVar :=
  match expression with
  | .GrinConstant values => Hs.foldMap freeValueVars values
  | .GrinBind vars valueExpression body =>
    (freeExprVars valueExpression) ++ (Hs.Set.difference (freeExprVars body) (Hs.Set.fromList vars))
  | .GrinStore node => freeNodeVars node
  | .GrinEnsureHeap requiredWords roots =>
    (freeValueVars requiredWords) ++ (Hs.foldMap freeValueVars roots)
  | .GrinAllocate requiredWords pinned roots =>
    (freeValueVars requiredWords) ++ ((freeValueVars pinned) ++ (Hs.foldMap freeValueVars roots))
  | .GrinSafepoint top roots => Hs.foldMap freeValueVars (Hs.maybe roots (· :: roots) top)
  | .GrinStoreUnchecked node => freeNodeVars node
  | .GrinStoreRec bindings body => freeStoreRecVars bindings body
  | .GrinStoreRecUnchecked bindings body => freeStoreRecVars bindings body
  | .GrinUpdate pointer value => (freeValueVars pointer) ++ (freeValueVars value)
  | .GrinUpdateBlackhole pointer value => (freeValueVars pointer) ++ (freeValueVars value)
  | .GrinEval _ _ value => freeValueVars value
  | .GrinFetch _ value => freeValueVars value
  | .GrinCpsEval _ _ value continuation => (freeValueVars value) ++ (freeValueVars continuation)
  | .GrinCall _ _ arguments => Hs.foldMap freeValueVars arguments
  | .GrinPrimitiveCall _ _ arguments => Hs.foldMap freeValueVars arguments
  | .GrinCpsPrimitiveCall _ _ arguments continuation =>
    (Hs.foldMap freeValueVars arguments) ++ (freeValueVars continuation)
  | .GrinApply _ function arguments =>
    (freeValueVars function) ++ (Hs.foldMap (Hs.foldMap freeValueVars) arguments)
  | .GrinForward => Hs.Set.empty
  | .GrinCpsApply _ function arguments continuation =>
    (freeValueVars function) ++
      ((Hs.foldMap (Hs.foldMap freeValueVars) arguments) ++ (freeValueVars continuation))
  | .GrinContinue continuation values =>
    (freeValueVars continuation) ++ (Hs.foldMap freeValueVars values)
  | .GrinCpsRaise exception continuation => (freeValueVars exception) ++ (freeValueVars continuation)
  | .GrinHalt values => Hs.foldMap freeValueVars values
  | .GrinExit status => freeValueVars status
  | .GrinIfWhnf value ready slow =>
    (freeValueVars value) ++ ((freeExprVars ready) ++ (freeExprVars slow))
  | .GrinCase scrutinee binder alternatives =>
    (freeValueVars scrutinee) ++ (Hs.foldMap (fun item => freeAlternativeVars binder item) alternatives)
  | .GrinThrow exception => freeValueVars exception
  | .GrinCatch _ action handler state =>
    (freeValueVars action) ++ ((freeValueVars handler) ++ (Hs.foldMap freeValueVars state))
  | .GrinForeignCallExpr _ arguments => Hs.foldMap freeValueVars arguments
termination_by (sizeOf expression, 0)
decreasing_by all_goals hs_decreasing

/-- `Aihc.Grin.Analysis.freeStoreRecVars` -/
def freeStoreRecVars (bindings : List (GrinVar × GrinNode)) (body : GrinExpr) : Hs.Set GrinVar :=
  Hs.Set.difference
    ((Hs.foldMap (fun x => freeNodeVars (Prod.snd x)) bindings) ++ (freeExprVars body))
    (Hs.Set.fromList (Hs.map Prod.fst bindings))
termination_by (sizeOf body, 1)
decreasing_by all_goals hs_decreasing

end

end Aihc.Grin.Analysis
