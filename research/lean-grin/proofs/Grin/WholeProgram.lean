import Grin.Refinement

/-!
# From function bodies to whole programs

`Refines` compares two expressions that run with the same functions. The
simplifier changes the body of each function at the same time. This file
closes the gap: when each new body refines the old body, then each expression
has the same behavior with the new functions.

The proof counts steps. An entry of a function takes one step, so the rest of
the evaluation is shorter, also when the function is recursive.
-/

namespace Grin

open Aihc.Grin.Syntax

/-- The program with a new body for each function. -/
def Program.mapBodies (P : Program) (new : List GrinVar → GrinExpr → GrinExpr) : Program :=
  { P with functions := fun f => (P.functions f).map fun (parameters, body) => (parameters, new parameters body) }

/-- Each new body refines the old body. The evaluation of a body starts with
values for the parameters only, and with a heap that has the property `Good`. -/
structure Replaces (P : Program) (new : List GrinVar → GrinExpr → GrinExpr) (Good : Heap → Prop) :
    Prop where
  prims : P.PrimsKeepNodes
  good : ∀ {H H'}, Good H → Heap.Later H H' → Good H'
  refines : ∀ {f parameters body}, P.functions f = some (parameters, body) →
    ∀ ws H, parameters.length = ws.length → Good H →
      Refines P (Rho.empty.bind parameters ws) H body (new parameters body)

variable {P : Program} {new : List GrinVar → GrinExpr → GrinExpr} {Good : Heap → Prop}

theorem mapBodies_value : value (P.mapBodies new) ρ v = value P ρ v := by
  cases v <;> rfl

theorem mapBodies_values : values (P.mapBodies new) ρ vs = values P ρ vs := by
  induction vs with
  | nil => rfl
  | cons v vs ih => simp only [values, mapBodies_value, ih]

/-- The entry of a function: the two programs go to different bodies. -/
def Entry (P : Program) (new : List GrinVar → GrinExpr → GrinExpr) (s t t' : State) : Prop :=
  ∃ f parameters body ws K H, P.functions f = some (parameters, body) ∧
    parameters.length = ws.length ∧ Heap.Later s.heap H ∧
    t = ⟨.run (Rho.empty.bind parameters ws) body, K, H⟩ ∧
    t' = ⟨.run (Rho.empty.bind parameters ws) (new parameters body), K, H⟩

/-- A step of the old program is a step of the new program, or it is an entry. -/
theorem Step.toNew (h : Step P s t) :
    Step (P.mapBodies new) s t ∨ ∃ t', Step (P.mapBodies new) s t' ∧ Entry P new s t t' := by
  have code : ∀ {f parameters body}, P.functions f = some (parameters, body) →
      (P.mapBodies new).functions f = some (parameters, new parameters body) := by
    intro f parameters body found
    simp [Program.mapBodies, found]
  cases h
  case call found body length =>
    exact .inr ⟨_, .call (mapBodies_values.trans found) (code body) length,
      _, _, _, _, _, _, body, length, .refl _, rfl, rfl⟩
  case forceThunk cell body length =>
    exact .inr ⟨_, .forceThunk cell (code body) length,
      _, _, _, _, _, _, body, length, .set cell (.inr (by simp)), rfl, rfl⟩
  case singleThunk found cell body length =>
    exact .inr ⟨_, .singleThunk (mapBodies_value.trans found) cell (code body) length,
      _, _, _, _, _, _, body, length, .set cell (.inr (by simp)), rfl, rfl⟩
  case constant found => exact .inl (.constant (mapBodies_values.trans found))
  case bind => exact .inl .bind
  case bound length => exact .inl (.bound length)
  case store found => exact .inl (.store (mapBodies_values.trans found))
  case fetch found cell => exact .inl (.fetch (mapBodies_value.trans found) cell)
  case prim found result => exact .inl (.prim (mapBodies_values.trans found) result)
  case case found seen selected => exact .inl (.case (mapBodies_value.trans found) seen selected)
  case evalLit found => exact .inl (.evalLit (mapBodies_value.trans found))
  case eval found => exact .inl (.eval (mapBodies_value.trans found))
  case forceNode cell => exact .inl (.forceNode cell)
  case forceInd cell => exact .inl (.forceInd cell)
  case update cell => exact .inl (.update cell)
  case singleOther found cell other => exact .inl (.singleOther (mapBodies_value.trans found) cell other)
  case singleLoc cell => exact .inl (.singleLoc cell)
  case singleLit => exact .inl .singleLit

/-- A step of the new program comes from a step of the old program. -/
theorem Step.toOld (h : Step (P.mapBodies new) s t') : ∃ t, Step P s t := by
  have code : ∀ {f parameters body'}, (P.mapBodies new).functions f = some (parameters, body') →
      ∃ body, P.functions f = some (parameters, body) := by
    intro f parameters body' found
    simp only [Program.mapBodies, Option.map_eq_some_iff] at found
    obtain ⟨⟨_, body⟩, found, same⟩ := found
    cases same
    exact ⟨body, found⟩
  cases h
  case call found body length =>
    exact ⟨_, .call (mapBodies_values.symm.trans found) (code body).choose_spec length⟩
  case forceThunk cell body length => exact ⟨_, .forceThunk cell (code body).choose_spec length⟩
  case singleThunk found cell body length =>
    exact ⟨_, .singleThunk (mapBodies_value.symm.trans found) cell (code body).choose_spec length⟩
  case constant found => exact ⟨_, .constant (mapBodies_values.symm.trans found)⟩
  case bind => exact ⟨_, .bind⟩
  case bound length => exact ⟨_, .bound length⟩
  case store found => exact ⟨_, .store (mapBodies_values.symm.trans found)⟩
  case fetch found cell => exact ⟨_, .fetch (mapBodies_value.symm.trans found) cell⟩
  case prim found result => exact ⟨_, .prim (mapBodies_values.symm.trans found) result⟩
  case case found seen selected => exact ⟨_, .case (mapBodies_value.symm.trans found) seen selected⟩
  case evalLit found => exact ⟨_, .evalLit (mapBodies_value.symm.trans found)⟩
  case eval found => exact ⟨_, .eval (mapBodies_value.symm.trans found)⟩
  case forceNode cell => exact ⟨_, .forceNode cell⟩
  case forceInd cell => exact ⟨_, .forceInd cell⟩
  case update cell => exact ⟨_, .update cell⟩
  case singleOther found cell other =>
    exact ⟨_, .singleOther (mapBodies_value.symm.trans found) cell other⟩
  case singleLoc cell => exact ⟨_, .singleLoc cell⟩
  case singleLit => exact ⟨_, .singleLit⟩

/-! ## States without a runtime error -/

/-- No runtime error comes after this state. -/
def SafeState (P : Program) (s : State) : Prop := ∀ t, Steps P s t → ¬Stuck P t

theorem SafeState.step (h : SafeState P s) (first : Step P s t) : SafeState P t :=
  fun u steps => h u (.step first steps)

theorem safe_of_final (h : Steps P s u) (final : Final u) : SafeState P s := by
  intro t steps stuck
  have := steps.to_final h final
  cases this with
  | refl => exact stuck.1 final
  | step first _ => exact stuck.2 _ first

/-- The top part of a safe state is safe. -/
theorem SafeState.top (h : SafeState P ⟨.run ρ e, K, H⟩) : Safe P ρ e H := fun _ steps stuck =>
  h _ (steps.frame K) stuck.unframe

/-- A rewrite of the expression on top of a stack keeps a state safe. -/
theorem SafeState.rewrite (refines : Refines P ρ H e e') (h : SafeState P ⟨.run ρ e, K, H⟩) :
    SafeState P ⟨.run ρ e', K, H⟩ := by
  intro t steps stuck
  rcases steps.unframe (K := []) with ⟨t', rfl, above⟩ | ⟨ws, H', run, after⟩
  · by_cases final : Final t'
    · obtain ⟨ws, H', rfl⟩ := final
      have run := refines.backward h.top above
      exact h _ (run.frame K) stuck
    · exact refines.safe h.top t' above ⟨final, fun u step => stuck.2 _ (step.frame K)⟩
  · have run := refines.backward h.top run
    exact h _ ((run.frame K).trans after) stuck

/-! ## The simulation -/

theorem Steps.good (r : Replaces P new Good) (good : Good s.heap) (first : Step P s t) : Good t.heap :=
  r.good good (first.later r.prims)

/-- A result of the old program is a result of the new program. -/
theorem Replaces.forward (r : Replaces P new Good) (n : Nat) :
    ∀ (s : State), Good s.heap → StepsN P n s u → Final u → Steps (P.mapBodies new) s u := by
  induction n using Nat.strongRecOn with
  | _ n ih =>
    intro s good steps final
    cases steps with
    | refl => exact .refl
    | @step _ t n _ first rest =>
      rcases first.toNew (new := new) with same | ⟨t', first', entry⟩
      · exact .step same (ih n (by omega) t (Steps.good r good first) rest final)
      · obtain ⟨f, parameters, body, ws, K, H, code, length, later, rfl, rfl⟩ := entry
        have good := r.good good later
        have refines := r.refines code ws H length good
        obtain ⟨_, _, rfl⟩ := id final
        rcases rest.unframe (K := []) rfl with ⟨t', same, above⟩ | ⟨i, j, rs, H', rfl, run, after⟩
        · -- The stack is empty, so the body gives the final result.
          simp only [State.mk.injEq] at same
          obtain ⟨control, stack, heap⟩ := same
          obtain ⟨_, rfl⟩ := List.append_eq_nil_iff.mp stack.symm
          obtain ⟨m, less, run⟩ := refines.forward
            (SafeState.top (safe_of_final (steps_iff.mpr ⟨_, rest⟩) ‹_›)) rest
          exact .step first' (ih m (by omega) _ good run ‹_›)
        · obtain ⟨m, less, run'⟩ := refines.forward
            (safe_of_final (steps_iff.mpr ⟨_, run⟩) ⟨_, _, rfl⟩) run
          exact .step first' (ih (m + j) (by omega) _ good ((run'.frame K).trans after) ‹_›)

/-- A result of the new program is a result of the old program. -/
theorem Replaces.backward (r : Replaces P new Good) :
    ∀ (s : State), Good s.heap → SafeState P s → StepsN (P.mapBodies new) n s u → Final u → Steps P s u := by
  induction n with
  | zero =>
    intro s _ _ steps _
    cases steps
    exact .refl
  | succ n ih =>
    intro s good safe steps final
    cases steps with
    | step first' rest =>
      obtain ⟨t, first⟩ := first'.toOld
      rcases first.toNew (new := new) with same | ⟨t', other, entry⟩
      · cases first'.deterministic same
        exact .step first (ih _ (Steps.good r good first) (safe.step first) rest final)
      · cases first'.deterministic other
        obtain ⟨f, parameters, body, ws, K, H, code, length, later, rfl, rfl⟩ := entry
        have good := r.good good later
        have refines := r.refines code ws H length good
        have safe := safe.step first
        have steps := ih _ good (safe.rewrite refines) rest final
        refine .step first ?_
        rcases steps.unframe (K := []) with ⟨t', rfl, above⟩ | ⟨rs, H', run, after⟩
        · obtain ⟨_, _, same⟩ := id final
          simp only [State.mk.injEq] at same
          obtain ⟨control, stack, heap⟩ := same
          obtain ⟨empty, rfl⟩ := List.append_eq_nil_iff.mp stack
          obtain ⟨c, K', H'⟩ := t'
          simp only at control empty heap
          subst control empty
          exact refines.backward safe.top above
        · exact ((refines.backward safe.top run).frame K).trans after

/-- The new program has no new runtime errors. -/
theorem Replaces.safe (r : Replaces P new Good) :
    ∀ (s : State), Good s.heap → SafeState P s → StepsN (P.mapBodies new) n s u → ¬Stuck (P.mapBodies new) u := by
  induction n with
  | zero =>
    intro s _ safe steps stuck
    cases steps
    refine safe _ .refl ⟨stuck.1, fun t first => ?_⟩
    rcases first.toNew (new := new) with first | ⟨_, first, _⟩ <;> exact stuck.2 _ first
  | succ n ih =>
    intro s good safe steps
    cases steps with
    | step first' rest =>
      obtain ⟨t, first⟩ := first'.toOld
      rcases first.toNew (new := new) with same | ⟨t', other, entry⟩
      · cases first'.deterministic same
        exact ih _ (Steps.good r good first) (safe.step first) rest
      · cases first'.deterministic other
        obtain ⟨f, parameters, body, ws, K, H, code, length, later, rfl, rfl⟩ := entry
        have good := r.good good later
        exact ih _ good ((safe.step first).rewrite (r.refines code ws H length good)) rest

/-- The behavior of an expression is the same with the new functions. -/
theorem Replaces.correct (r : Replaces P new Good) (good : Good H) (safe : Safe P ρ e H) :
    Safe (P.mapBodies new) ρ e H ∧
      ∀ ws H', Runs P ρ e H ws H' ↔ Runs (P.mapBodies new) ρ e H ws H' := by
  refine ⟨fun t steps => ?_, fun ws H' => ⟨fun run => ?_, fun run => ?_⟩⟩
  · obtain ⟨n, steps⟩ := steps_iff.mp steps
    exact r.safe _ good safe steps
  · obtain ⟨n, run⟩ := steps_iff.mp run
    exact r.forward n _ good run ⟨_, _, rfl⟩
  · obtain ⟨n, run⟩ := steps_iff.mp run
    exact r.backward _ good safe run ⟨_, _, rfl⟩

end Grin
