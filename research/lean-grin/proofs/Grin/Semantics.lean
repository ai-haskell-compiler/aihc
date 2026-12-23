import Grin.Machine

/-!
# Facts about the machine

This file has the facts that do not depend on the simplifier:

* `Step.deterministic`: a state has at most one next state.
* `runs_bind` and `safe_bind`: the evaluation of a `GrinBind` is the
  evaluation of its value and then of its body.
* `runs_atomic` and `safe_atomic`: the evaluation of an expression that gives
  its result in one step.
-/

namespace Grin

open Aihc.Grin.Syntax

variable {P : Program}

theorem Steps.trans (h : Steps P s t) (h' : Steps P t u) : Steps P s u := by
  induction h with
  | refl => exact h'
  | step first _ ih => exact .step first (ih h')

theorem Steps.one (h : Step P s t) : Steps P s t := .step h .refl

/-- An exact number of steps. The proofs about whole programs count steps. -/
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

/-- `Runs` with the number of steps. -/
def RunsN (P : Program) (n : Nat) (ρ : Rho) (e : GrinExpr) (H : Heap) (ws : List Val) (H' : Heap) :
    Prop :=
  StepsN P n ⟨.run ρ e, [], H⟩ ⟨.ret ws, [], H'⟩

theorem runs_iff : Runs P ρ e H ws H' ↔ ∃ n, RunsN P n ρ e H ws H' := steps_iff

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

/-! ## The stack

A step looks at the top frame only. The frames below it have no effect. -/

theorem Step.frame (h : Step P ⟨c, K, H⟩ ⟨c', K', H'⟩) (L : Stack) :
    Step P ⟨c, K ++ L, H⟩ ⟨c', K' ++ L, H'⟩ := by
  cases h <;> (try simp only [List.cons_append]) <;> (constructor <;> assumption)

theorem StepsN.frame (h : StepsN P n s t) (L : Stack) :
    StepsN P n ⟨s.control, s.stack ++ L, s.heap⟩ ⟨t.control, t.stack ++ L, t.heap⟩ := by
  induction h with
  | refl => exact .refl
  | step first _ ih => exact .step (first.frame L) ih

theorem Steps.frame (h : Steps P s t) (L : Stack) :
    Steps P ⟨s.control, s.stack ++ L, s.heap⟩ ⟨t.control, t.stack ++ L, t.heap⟩ :=
  let ⟨n, h⟩ := steps_iff.mp h
  steps_iff.mpr ⟨n, h.frame L⟩

/-- A step with frames below is also a step without them, when the state
without them is not final. -/
theorem Step.unframe (h : Step P ⟨c, K ++ L, H⟩ t) (running : ¬Final ⟨c, K, H⟩) :
    ∃ t', t = ⟨t'.control, t'.stack ++ L, t'.heap⟩ ∧ Step P ⟨c, K, H⟩ t' := by
  cases K with
  | nil =>
    rw [List.nil_append] at h
    cases h
    case bound | update | singleLoc | singleLit => exact absurd ⟨_, _, rfl⟩ running
    all_goals
      first
        | exact ⟨⟨_, [], _⟩, rfl, by constructor <;> assumption⟩
        | exact ⟨⟨_, [_], _⟩, rfl, by constructor <;> assumption⟩
  | cons frame K =>
    rw [List.cons_append] at h
    cases h
    all_goals
      first
        | exact ⟨⟨_, K, _⟩, rfl, by constructor <;> assumption⟩
        | exact ⟨⟨_, frame :: K, _⟩, rfl, by constructor <;> assumption⟩
        | exact ⟨⟨_, _ :: frame :: K, _⟩, rfl, by constructor <;> assumption⟩

/-- An evaluation with frames below stays above them, or it first gives a
result to them. -/
theorem StepsN.unframe (h : StepsN P n s t) (start : s = ⟨c, K ++ L, H⟩) :
    (∃ t', t = ⟨t'.control, t'.stack ++ L, t'.heap⟩ ∧ StepsN P n ⟨c, K, H⟩ t') ∨
      ∃ i j ws H', n = i + j ∧ StepsN P i ⟨c, K, H⟩ ⟨.ret ws, [], H'⟩ ∧
        StepsN P j ⟨.ret ws, L, H'⟩ t := by
  induction h generalizing c K H with
  | refl => exact .inl ⟨⟨c, K, H⟩, start, .refl⟩
  | @step _ _ n _ first rest ih =>
    subst start
    by_cases final : Final ⟨c, K, H⟩
    · obtain ⟨ws, H', same⟩ := final
      obtain ⟨rfl, rfl, rfl⟩ := State.mk.inj same
      exact .inr ⟨0, n + 1, ws, _, by omega, .refl, .step first rest⟩
    · obtain ⟨t', rfl, first'⟩ := first.unframe final
      rcases ih rfl with ⟨t'', same, rest'⟩ | ⟨i, j, ws, H', count, rest', after⟩
      · exact .inl ⟨t'', same, .step first' rest'⟩
      · exact .inr ⟨i + 1, j, ws, H', by omega, .step first' rest', after⟩

theorem Steps.unframe (h : Steps P ⟨c, K ++ L, H⟩ t) :
    (∃ t', t = ⟨t'.control, t'.stack ++ L, t'.heap⟩ ∧ Steps P ⟨c, K, H⟩ t') ∨
      ∃ ws H', Steps P ⟨c, K, H⟩ ⟨.ret ws, [], H'⟩ ∧ Steps P ⟨.ret ws, L, H'⟩ t := by
  obtain ⟨n, h⟩ := steps_iff.mp h
  rcases h.unframe rfl with ⟨t', same, above⟩ | ⟨i, j, ws, H', _, above, after⟩
  · exact .inl ⟨t', same, steps_iff.mpr ⟨n, above⟩⟩
  · exact .inr ⟨ws, H', steps_iff.mpr ⟨i, above⟩, steps_iff.mpr ⟨j, after⟩⟩

/-! ## Binds -/

theorem runsN_bind :
    RunsN P n ρ (.GrinBind xs e body) H rs H₂ ↔
      ∃ i j ws H₁, n = i + j + 2 ∧ RunsN P i ρ e H ws H₁ ∧ xs.length = ws.length ∧
        RunsN P j (ρ.bind xs ws) body H₁ rs H₂ := by
  constructor
  · intro h
    cases h with
    | step first rest =>
      cases first
      rcases rest.unframe (K := []) (L := [.bind xs body ρ]) rfl with
        ⟨t', same, _⟩ | ⟨i, j, ws, H₁, count, value, after⟩
      · simp at same
      · cases after with
        | step first rest =>
          cases first with
          | bound length => exact ⟨i, _, ws, H₁, by omega, value, length, rest⟩
  · rintro ⟨i, j, ws, H₁, rfl, value, length, rest⟩
    have := (value.frame [.bind xs body ρ]).trans (.step (.bound length) rest)
    exact .step .bind this

theorem runs_bind :
    Runs P ρ (.GrinBind xs e body) H rs H₂ ↔
      ∃ ws H₁, Runs P ρ e H ws H₁ ∧ xs.length = ws.length ∧ Runs P (ρ.bind xs ws) body H₁ rs H₂ := by
  simp only [runs_iff]
  constructor
  · rintro ⟨n, h⟩
    obtain ⟨i, j, ws, H₁, _, value, length, rest⟩ := runsN_bind.mp h
    exact ⟨ws, H₁, ⟨i, value⟩, length, ⟨j, rest⟩⟩
  · rintro ⟨ws, H₁, ⟨i, value⟩, length, ⟨j, rest⟩⟩
    exact ⟨i + j + 2, runsN_bind.mpr ⟨i, j, ws, H₁, rfl, value, length, rest⟩⟩

theorem Stuck.unframe (h : Stuck P ⟨c, K, H⟩) : Stuck P ⟨c, K ++ L, H⟩ := by
  constructor
  · rintro ⟨ws, H', same⟩
    simp only [State.mk.injEq, List.append_eq_nil_iff] at same
    exact h.1 ⟨ws, H', by simp [same]⟩
  · intro t step
    obtain ⟨t', _, step'⟩ := step.unframe h.1
    exact h.2 _ step'

theorem safe_bind :
    Safe P ρ (.GrinBind xs e body) H ↔
      Safe P ρ e H ∧
        ∀ ws H₁, Runs P ρ e H ws H₁ → xs.length = ws.length ∧ Safe P (ρ.bind xs ws) body H₁ := by
  constructor
  · intro safe
    refine ⟨?_, ?_⟩
    · intro s steps stuck
      exact safe _ (.step .bind (steps.frame [.bind xs body ρ])) stuck.unframe
    · intro ws H₁ value
      have there : Steps P _ _ := .step .bind (value.frame [.bind xs body ρ])
      have length : xs.length = ws.length := by
        apply Classical.byContradiction
        intro wrong
        refine safe _ there ⟨?_, ?_⟩
        · rintro ⟨_, _, same⟩
          simp at same
        · intro t step
          cases step
          contradiction
      exact ⟨length, fun s steps => safe s (there.trans (.step (.bound length) steps))⟩
  · rintro ⟨value, rest⟩ s steps stuck
    cases steps with
    | refl => exact stuck.2 _ .bind
    | step first steps =>
      cases first
      rcases steps.unframe (K := []) (L := [.bind xs body ρ]) with ⟨t', rfl, above⟩ | ⟨ws, H₁, result, after⟩
      · by_cases final : Final t'
        · obtain ⟨ws, H₁, rfl⟩ := final
          exact stuck.2 _ (.bound (rest ws H₁ above).1)
        · refine value t' above ⟨final, fun u step => stuck.2 _ (step.frame [.bind xs body ρ])⟩
      · obtain ⟨length, body⟩ := rest ws H₁ result
        cases after with
        | refl => exact stuck.2 _ (.bound length)
        | step first after =>
          cases first
          exact body s after stuck

/-! ## Expressions that give a result in one step -/

theorem runs_atomic (h : Step P ⟨.run ρ e, [], H⟩ ⟨.ret ws, [], H₁⟩) :
    Runs P ρ e H ws' H₂ ↔ ws' = ws ∧ H₂ = H₁ :=
  ⟨fun h' => Runs.deterministic h' (Steps.one h), fun ⟨h₁, h₂⟩ => h₁ ▸ h₂ ▸ Steps.one h⟩

theorem safe_atomic (h : Step P ⟨.run ρ e, [], H⟩ ⟨.ret ws, [], H₁⟩) : Safe P ρ e H := by
  intro s steps stuck
  cases steps with
  | refl => exact stuck.2 _ h
  | step first rest =>
    cases first.deterministic h
    cases rest with
    | refl => exact stuck.1 ⟨_, _, rfl⟩
    | step first _ => cases first

/-- A safe expression that is not a value has a first step. -/
theorem Safe.first (h : Safe P ρ e H) : ∃ t, Step P ⟨.run ρ e, [], H⟩ t := by
  apply Classical.byContradiction
  intro none
  refine h _ .refl ⟨?_, fun t step => none ⟨t, step⟩⟩
  rintro ⟨_, _, same⟩
  simp at same

end Grin
