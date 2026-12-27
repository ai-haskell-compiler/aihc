import Grin.Simplify

/-!
# The rule for `eval`

The rule replaces `eval v` with `v` when the simplifier knows that `v` points
at a node in weak-head normal form. This file has the semantic core of the
rule: the two expressions give the same result and leave the same heap.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P : Program}

/-- The evaluation of a value in weak-head normal form gives the value and
does not change the heap. It holds in both modes, and with each stack.

A pointer at an indirection is not a counterexample. `Whnf` excludes it,
because its evaluation gives the target of the indirection. -/
theorem eval_whnf (found : value P ρ v = some w) (whnf : Whnf H w) :
    Steps P ⟨.run ρ (.GrinEval mode rep v), K, H⟩ ⟨.ret [w], K, H⟩ := by
  cases w with
  | lit l => exact .one (.evalLit found)
  | loc a =>
    obtain ⟨tag, ws, cell⟩ := whnf
    refine .step ?_ (.one (.forceNode cell))
    cases mode with
    | EvalUpdate => exact .eval found
    | EvalSingleEntry => exact .singleOther found cell (by simp)

/-- A constant of one value gives the value in one step. -/
theorem constant_step (found : value P ρ v = some w) :
    Step P ⟨.run ρ (.GrinConstant (.«:» v .«[]»)), K, H⟩ ⟨.ret [w], K, H⟩ :=
  .constant (by simp [items, values, found])

/-- The rule for `eval` is correct. The result of the simplifier and the
source go to the same state, with each stack. The heap does not change. -/
theorem eval_rule_correct (inside : EnvIn env S) (ok : EnvOK P env ρ H) (known : isEvaluated env v = some .True)
    (lifted : «$fEqGrinRep$c==» rep liftedGrinRep = some .True) :
    ∃ e' fv w, simplifyExpr env (.GrinEval mode rep v) = some (.«(,)» e' fv) ∧
      Steps P ⟨.run ρ (.GrinEval mode rep v), K, H⟩ ⟨.ret [w], K, H⟩ ∧
      Steps P ⟨.run ρ e', K, H⟩ ⟨.ret [w], K, H⟩ :=
  let ⟨w, found, whnf⟩ := isEvaluated_whnf inside ok known
  ⟨_, _, w, by rw [simplifyExpr.eq_def]; exact bind_eq known (bind_eq lifted rfl),
    eval_whnf found whnf, .one (constant_step found)⟩

end Grin
