import Grin.Machine

/-!
# Facts about the machine

This file has the facts that do not depend on the simplifier:

* `Step.deterministic`: a state has at most one next state.
* `Steps.to_final`: all evaluations from one state go to the same final state.
-/

namespace Grin

open Aihc.Grin.Syntax

variable {P : Program}

theorem Steps.trans (h : Steps P s t) (h' : Steps P t u) : Steps P s u := by
  induction h with
  | refl => exact h'
  | step first _ ih => exact .step first (ih h')

theorem Steps.one (h : Step P s t) : Steps P s t := .step h .refl

/-- An exact number of steps. -/
inductive StepsN (P : Program) : Nat → State → State → Prop where
  | refl : StepsN P 0 s s
  | step : Step P s t → StepsN P n t u → StepsN P (n + 1) s u

theorem steps_iff : Steps P s t ↔ ∃ n, StepsN P n s t := by
  constructor
  · intro h
    induction h with
    | refl => exact ⟨0, .refl⟩
    | step first _ ih => exact ⟨ih.choose + 1, .step first ih.choose_spec⟩
  · rintro ⟨n, h⟩
    induction h with
    | refl => exact .refl
    | step first _ ih => exact .step first ih

theorem StepsN.trans (h : StepsN P n s t) (h' : StepsN P m t u) : StepsN P (n + m) s u := by
  induction h with
  | refl => simpa using h'
  | step first _ ih => exact Nat.succ_add _ _ ▸ .step first (ih h')

/-! ## Determinism -/

theorem storedCell_injective (h : storedCell tag ws = storedCell tag ws') : ws = ws' := by
  cases tag <;> simp_all [storedCell]

theorem Step.deterministic (h : Step P s t) (h' : Step P s u) : t = u := by
  cases h <;> cases h' <;> simp_all
  case fetch.fetch cell _ _ cell' => exact storedCell_injective cell'
  case singleThunk.singleOther other _ same => exact other _ _ same.symm

theorem Final.no_step (h : Final s) : ¬Step P s t := by
  obtain ⟨ws, H, rfl⟩ := h
  intro step
  cases step

/-- Two evaluations from one state are on the same path. When one of them is
at a final state, the other one can go there. -/
theorem Steps.to_final (h : Steps P s t) (h' : Steps P s u) (final : Final u) : Steps P t u := by
  induction h with
  | refl => exact h'
  | step first _ ih =>
    cases h' with
    | refl => exact absurd first final.no_step
    | step first' rest => exact ih (first.deterministic first' ▸ rest)

/-- An evaluation has at most one result. -/
theorem Runs.deterministic (h : Runs P ρ e H ws H₁) (h' : Runs P ρ e H ws' H₂) :
    ws = ws' ∧ H₁ = H₂ := by
  have := Steps.to_final h h' ⟨ws', H₂, rfl⟩
  cases this with
  | refl => exact ⟨rfl, rfl⟩
  | step first _ => cases first

end Grin
