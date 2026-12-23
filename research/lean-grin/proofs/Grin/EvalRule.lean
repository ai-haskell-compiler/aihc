import Grin.Invariant

/-!
# The rule for `eval`

The rule replaces `eval v` with `v` when the simplifier knows that `v` points
at a node in weak-head normal form. This file has the semantic core of the
rule: the two expressions give the same result and leave the same heap.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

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
    Step P ⟨.run ρ (.GrinConstant [v]), K, H⟩ ⟨.ret [w], K, H⟩ :=
  .constant (by simp [values, found])

/-- The state of an evaluation that will give a value in weak-head normal
form: it evaluates a cell, or such an evaluation is below on the stack, or it
has the value. -/
inductive Forcing : State → Prop where
  | force : Forcing ⟨.force a, [], H⟩
  | update : Forcing ⟨c, K ++ [.update a], H⟩
  | single : Forcing ⟨c, K ++ [.single], H⟩
  | value : Whnf H w → Forcing ⟨.ret [w], [], H⟩

theorem Forcing.step (h : Forcing s) (first : Step P s t) : Forcing t := by
  cases h with
  | force =>
    cases first with
    | forceNode cell => exact .value ⟨_, _, cell⟩
    | forceInd => exact .force
    | forceThunk => exact .update (K := [])
  | value => cases first
  | @update c K H a =>
    by_cases final : Final ⟨c, K, H⟩
    · obtain ⟨ws, H', same⟩ := final
      obtain ⟨rfl, rfl, rfl⟩ := State.mk.inj same
      cases first with
      | update => exact .force
    · obtain ⟨t', rfl, _⟩ := first.unframe final
      exact .update
  | @single c K H =>
    by_cases final : Final ⟨c, K, H⟩
    · obtain ⟨ws, H', same⟩ := final
      obtain ⟨rfl, rfl, rfl⟩ := State.mk.inj same
      cases first with
      | singleLoc cell => exact .value ⟨_, _, cell⟩
      | singleLit => exact .value trivial
    · obtain ⟨t', rfl, _⟩ := first.unframe final
      exact .single

theorem Forcing.result (h : Forcing s) (steps : Steps P s ⟨.ret ws, [], H⟩) :
    ∃ w, ws = [w] ∧ Whnf H w := by
  generalize same : (⟨.ret ws, [], H⟩ : State) = t at steps
  induction steps with
  | refl =>
    subst same
    generalize same : (⟨.ret ws, [], H⟩ : State) = s at h
    cases h with
    | force => simp at same
    | update => simp at same
    | single => simp at same
    | value whnf =>
      simp only [State.mk.injEq, Control.ret.injEq, true_and] at same
      obtain ⟨rfl, rfl⟩ := same
      exact ⟨_, rfl, whnf⟩
  | step first _ ih => exact ih (h.step first) same

/-- An evaluation that ends gives a value in weak-head normal form. This is
why the simplifier adds the binder of an `eval` to `envEvaluated`. -/
theorem eval_result (h : Runs P ρ (.GrinEval mode rep v) H ws H') : ∃ w, ws = [w] ∧ Whnf H' w := by
  cases h with
  | step first rest =>
    refine Forcing.result ?_ rest
    cases first with
    | evalLit => exact .value trivial
    | eval => exact .force
    | singleOther => exact .force
    | singleThunk => exact .single (K := [])

end Grin
