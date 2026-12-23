import Grin.Run
import Grin.Semantics
import Grin.Equality

/-!
# The executable machine is the relational machine

`step?_iff` proves that `step?` gives exactly the steps of `Step`. A result of
`run` is thus an evaluation of the model.
-/

namespace Grin

open Aihc.Grin.Syntax

variable {P : Program}

theorem fetched_iff : fetched tag c = some ws ↔ c = storedCell tag ws := by
  constructor
  · intro h
    cases c <;> cases tag <;> simp_all [fetched, storedCell]
  · rintro rfl
    cases tag <;> simp [fetched, storedCell]

theorem enter_iff : enter P f ws K H = some t ↔
    ∃ parameters body, P.functions f = some (parameters, body) ∧ parameters.length = ws.length ∧
      t = ⟨.run (Rho.empty.bind parameters ws) body, K, H⟩ := by
  simp only [enter, Option.bind_eq_bind, Option.bind_eq_some_iff, guard, Option.pure_def,
    Option.some.injEq]
  constructor
  · rintro ⟨⟨parameters, body⟩, code, _, length, rfl⟩
    split at length
    · next same => exact ⟨parameters, body, code, same, rfl⟩
    · simp at length
  · rintro ⟨parameters, body, code, length, rfl⟩
    exact ⟨(parameters, body), code, (), by simp [length], rfl⟩

theorem step?_of_step (h : Step P s t) : step? P s = some t := by
  cases h
  case call found code length =>
    simp only [step?, found]
    exact enter_iff.mpr ⟨_, _, code, length, rfl⟩
  case forceThunk cell code length =>
    simp only [step?, cell]
    exact enter_iff.mpr ⟨_, _, code, length, rfl⟩
  case singleThunk found cell code length =>
    simp only [step?, found, cell]
    exact enter_iff.mpr ⟨_, _, code, length, rfl⟩
  case fetch found cell => simp [step?, found, cell, fetched_iff.mpr rfl]
  case singleOther found cell other =>
    simp only [step?, found, cell]
    cases ‹Cell› <;> simp_all
  case evalLit found => simp [step?, found]
  all_goals simp_all [step?]

theorem step_of_step? (h : step? P s = some t) : Step P s t := by
  obtain ⟨c, K, H⟩ := s
  cases c with
  | run ρ e =>
    cases e
    all_goals
      simp only [step?, Option.bind_eq_bind, Option.bind_eq_some_iff, Option.pure_def,
        Option.some.injEq, reduceCtorEq, enter_iff, Prod.exists] at h
    case GrinConstant => obtain ⟨ws, found, rfl⟩ := h; exact .constant found
    case GrinBind => subst h; exact .bind
    case GrinStore n => obtain ⟨ws, found, rfl⟩ := h; exact .store found
    case GrinFetch =>
      split at h
      · next found =>
        simp only [Option.bind_eq_some_iff, Option.some.injEq] at h
        obtain ⟨ws, ⟨c, cell, read⟩, rfl⟩ := h
        exact .fetch found (fetched_iff.mp read ▸ cell)
      · simp at h
    case GrinCall =>
      obtain ⟨ws, found, parameters, body, code, length, rfl⟩ := h
      exact .call found code length
    case GrinPrimitiveCall =>
      obtain ⟨ws, found, rs, H', result, rfl⟩ := h
      exact .prim found result
    case GrinCase =>
      obtain ⟨w, found, i, seen, alternative, fields, selected, rfl⟩ := h
      exact .case found seen selected
    case GrinEval =>
      split at h
      · next found => cases h; exact .evalLit found
      · next found =>
        split at h
        · cases h; exact .eval found
        · next cell =>
          obtain ⟨parameters, body, code, length, rfl⟩ := enter_iff.mp h
          exact .singleThunk found cell code length
        · next other cell => cases h; exact .singleOther found cell fun f ws same => other f ws same
        · simp at h
      · simp at h
  | force a =>
    simp only [step?] at h
    split at h
    · next cell => cases h; exact .forceNode cell
    · next cell => cases h; exact .forceInd cell
    · next cell =>
      obtain ⟨parameters, body, code, length, rfl⟩ := enter_iff.mp h
      exact .forceThunk cell code length
    · simp at h
  | ret ws =>
    simp only [step?] at h
    split at h
    · split at h
      · next length => cases h; exact .bound length
      · simp at h
    · split at h
      · next cell => cases h; exact .update cell
      · simp at h
    · cases h; exact .singleLit
    · split at h
      · next cell => cases h; exact .singleLoc cell
      · simp at h
    · simp at h

/-- The executable step and the relation agree. -/
theorem step?_iff : step? P s = some t ↔ Step P s t := ⟨step_of_step?, step?_of_step⟩

/-- A result of `run` is an evaluation of the model. -/
theorem run_result (h : run P fuel s = .result ws H) : Steps P s ⟨.ret ws, [], H⟩ := by
  induction fuel generalizing s with
  | zero => simp [run] at h
  | succ fuel ih =>
    simp only [run] at h
    split at h
    · next first => exact .step (step_of_step? first) (ih h)
    · split at h
      · cases h; exact .refl
      · simp at h

/-- An error of `run` is a stuck state of the model. -/
theorem run_error (h : run P fuel s = .error t) : Steps P s t ∧ Stuck P t := by
  induction fuel generalizing s with
  | zero => simp [run] at h
  | succ fuel ih =>
    simp only [run] at h
    split at h
    · next first => exact ⟨.step (step_of_step? first) (ih h).1, (ih h).2⟩
    · next none =>
      split at h
      · simp at h
      · next notFinal =>
        cases h
        refine ⟨.refl, ?_, ?_⟩
        · rintro ⟨ws, H, rfl⟩
          exact notFinal ws H rfl
        · intro u first
          simp [step?_of_step first] at none

end Grin
