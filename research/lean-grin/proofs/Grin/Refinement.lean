import Grin.BindResults

/-!
# The correctness property

`Refines P ρ H e e'` compares a source expression `e` with a target
expression `e'`. When the source has no runtime error, then

1. the target has no runtime error, and
2. the two give the same results and leave the same heap.

A corollary is that one of them runs for ever if and only if the other one
does (`Refines.diverges`). `README.md` in this directory tells why a forward
simulation alone is not sufficient.

The target also takes at most as many steps as the source. The proof about
whole programs uses this count.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

variable {P : Program}

structure Refines (P : Program) (ρ : Rho) (H : Heap) (e e' : GrinExpr) : Prop where
  safe : Safe P ρ e H → Safe P ρ e' H
  forward : Safe P ρ e H → RunsN P n ρ e H ws H' → ∃ m, m ≤ n ∧ RunsN P m ρ e' H ws H'
  backward : Safe P ρ e H → Runs P ρ e' H ws H' → Runs P ρ e H ws H'

theorem Refines.refl (e : GrinExpr) : Refines P ρ H e e :=
  ⟨id, fun _ run => ⟨_, Nat.le_refl _, run⟩, fun _ run => run⟩

/-- The source and the target have the same results. -/
theorem Refines.results (h : Refines P ρ H e e') (safe : Safe P ρ e H) :
    Runs P ρ e H ws H' ↔ Runs P ρ e' H ws H' := by
  refine ⟨fun run => ?_, h.backward safe⟩
  obtain ⟨n, run⟩ := runs_iff.mp run
  obtain ⟨m, _, run⟩ := h.forward safe run
  exact runs_iff.mpr ⟨m, run⟩

/-- An evaluation without a runtime error and without a result. -/
def Diverges (P : Program) (ρ : Rho) (e : GrinExpr) (H : Heap) : Prop :=
  Safe P ρ e H ∧ ∀ ws H', ¬Runs P ρ e H ws H'

theorem Refines.diverges (h : Refines P ρ H e e') (safe : Safe P ρ e H) :
    Diverges P ρ e H ↔ Diverges P ρ e' H := by
  constructor
  · rintro ⟨_, none⟩
    exact ⟨h.safe safe, fun ws H' run => none ws H' (h.backward safe run)⟩
  · rintro ⟨_, none⟩
    exact ⟨safe, fun ws H' run => none ws H' ((h.results safe).mp run)⟩

/-! ## The free variables

`simplifyExpr` gives a set of variables with its result. `bindSimplified`
uses the set to remove a bind. The set must thus have each variable that the
result reads. -/

/-- Two environments agree on a set of variables. -/
def Agree (fv : Hs.Set GrinVar) (ρ₁ ρ₂ : Rho) : Prop :=
  ∀ x, fv.Has x → ρ₁ (key x) = ρ₂ (key x)

theorem Agree.symm (h : Agree fv ρ₁ ρ₂) : Agree fv ρ₂ ρ₁ := fun x has => (h x has).symm

/-- The behavior of an expression depends only on a set of variables. -/
structure Covers (P : Program) (e : GrinExpr) (fv : Hs.Set GrinVar) : Prop where
  safe : Agree fv ρ₁ ρ₂ → Safe P ρ₁ e H → Safe P ρ₂ e H
  runs : Agree fv ρ₁ ρ₂ → RunsN P n ρ₁ e H ws H' → RunsN P n ρ₂ e H ws H'

/-- The first step decides the behavior. -/
theorem covers_of_step
    (h : ∀ ρ₁ ρ₂ H t, Agree fv ρ₁ ρ₂ → Step P ⟨.run ρ₁ e, [], H⟩ t → Step P ⟨.run ρ₂ e, [], H⟩ t) :
    Covers P e fv where
  safe agree safe s steps stuck := by
    cases steps with
    | refl =>
      obtain ⟨t, first⟩ := safe.first
      exact stuck.2 t (h _ _ _ _ agree first)
    | step first rest => exact safe s (.step (h _ _ _ _ agree.symm first) rest) stuck
  runs agree run := by
    cases run with
    | step first rest => exact .step (h _ _ _ _ agree first) rest

theorem value_agree (h : Agree fv ρ₁ ρ₂) (has : ∀ x, (freeValueVars v).Has x → fv.Has x) :
    value P ρ₁ v = value P ρ₂ v := by
  cases v with
  | GrinVarValue x =>
    exact h x (has x (by simp [freeValueVars, Std.ReflOrd.compare_self]))
  | _ => rfl

theorem values_agree (h : Agree fv ρ₁ ρ₂)
    (has : ∀ x, (Hs.foldMap freeValueVars vs).Has x → fv.Has x) :
    values P ρ₁ vs = values P ρ₂ vs :=
  values_congr fun v member => value_agree h fun x found =>
    has x (Hs.Set.has_foldMap.mpr ⟨v, member, found⟩)

theorem covers_constant : Covers P (.GrinConstant vs) (Hs.foldMap freeValueVars vs) :=
  covers_of_step fun _ _ _ _ agree step => by
    cases step with
    | constant found => exact .constant (values_agree agree (fun _ h => h) ▸ found)

theorem covers_eval : Covers P (.GrinEval .EvalUpdate rep v) (freeValueVars v) :=
  covers_of_step fun _ _ _ _ agree step => by
    have same := value_agree (P := P) (v := v) agree fun _ h => h
    cases step with
    | evalLit found => exact .evalLit (same ▸ found)
    | eval found => exact .eval (same ▸ found)

theorem covers_fetch : Covers P (.GrinFetch tag v) (freeValueVars v) :=
  covers_of_step fun _ _ _ _ agree step => by
    have same := value_agree (P := P) (v := v) agree fun _ h => h
    cases step with
    | fetch found cell => exact .fetch (same ▸ found) cell

theorem covers_call : Covers P (.GrinCall rep f vs) (Hs.foldMap freeValueVars vs) :=
  covers_of_step fun _ _ _ _ agree step => by
    have same := values_agree (P := P) (vs := vs) agree fun _ h => h
    cases step with
    | call found code length => exact .call (same ▸ found) code length

theorem covers_prim : Covers P (.GrinPrimitiveCall rep name vs) (Hs.foldMap freeValueVars vs) :=
  covers_of_step fun _ _ _ _ agree step => by
    have same := values_agree (P := P) (vs := vs) agree fun _ h => h
    cases step with
    | prim found result => exact .prim (same ▸ found) result

theorem Rho.bind_agree {ρ₁ ρ₂ : Rho} (length : xs.length = ws.length)
    (h : (∀ x ∈ xs, key x ≠ k) → ρ₁ k = ρ₂ k) : (ρ₁.bind xs ws) k = (ρ₂.bind xs ws) k := by
  induction xs generalizing ws ρ₁ ρ₂ with
  | nil => exact h (by simp)
  | cons x xs ih =>
    cases ws with
    | nil => simp at length
    | cons w ws =>
      refine ih (Nat.succ.inj length) fun other => ?_
      simp only [Rho.set]
      split
      · rfl
      · next different =>
        refine h fun y member => ?_
        cases member with
        | head => exact fun same => different same.symm
        | tail _ member => exact other y member

theorem covers_bind (first : Covers P e fv) (second : Covers P body fv') :
    Covers P (.GrinBind xs e body) (fv ++ Hs.Set.difference fv' (Hs.Set.fromList xs)) := by
  have left : ∀ {ρ₁ ρ₂}, Agree (fv ++ Hs.Set.difference fv' (Hs.Set.fromList xs)) ρ₁ ρ₂ →
      Agree fv ρ₁ ρ₂ := fun agree x has => agree x (Hs.Set.has_append.mpr (.inl has))
  have right : ∀ {ρ₁ ρ₂ ws}, xs.length = ws.length →
      Agree (fv ++ Hs.Set.difference fv' (Hs.Set.fromList xs)) ρ₁ ρ₂ →
      Agree fv' (ρ₁.bind xs ws) (ρ₂.bind xs ws) := by
    intro ρ₁ ρ₂ ws length agree x has
    refine Rho.bind_agree length fun other => agree x (Hs.Set.has_append.mpr (.inr ?_))
    simp only [Hs.Set.has_difference, Hs.Set.has_fromList, compare_eq, not_exists, not_and]
    exact ⟨has, other⟩
  constructor
  · intro ρ₁ ρ₂ H agree safe
    obtain ⟨safeValue, rest⟩ := safe_bind.mp safe
    refine safe_bind.mpr ⟨first.safe (left agree) safeValue, fun ws H₁ run => ?_⟩
    obtain ⟨n, run⟩ := runs_iff.mp run
    obtain ⟨length, safeBody⟩ := rest ws H₁ (runs_iff.mpr ⟨n, first.runs (left agree).symm run⟩)
    exact ⟨length, second.safe (right length agree) safeBody⟩
  · intro ρ₁ ρ₂ n H ws H' agree run
    obtain ⟨i, j, vs, H₁, count, value, length, rest⟩ := runsN_bind.mp run
    exact runsN_bind.mpr
      ⟨i, j, vs, H₁, count, first.runs (left agree) value, length, second.runs (right length agree) rest⟩

/-! ## Composition -/

theorem Refines.trans (h : Refines P ρ H e₁ e₂) (h' : Refines P ρ H e₂ e₃) : Refines P ρ H e₁ e₃ where
  safe safe := h'.safe (h.safe safe)
  forward safe run :=
    let ⟨_, less, run⟩ := h.forward safe run
    let ⟨k, less', run⟩ := h'.forward (h.safe safe) run
    ⟨k, Nat.le_trans less' less, run⟩
  backward safe run := h.backward safe (h'.backward (h.safe safe) run)

/-- A rewrite of the value and a rewrite of the body give a rewrite of the
bind. The body must be correct only for the results that the value has. -/
theorem Refines.bind (value : Refines P ρ H e e')
    (rest : ∀ ws H₁, Runs P ρ e H ws H₁ → xs.length = ws.length →
      Refines P (ρ.bind xs ws) H₁ body body') :
    Refines P ρ H (.GrinBind xs e body) (.GrinBind xs e' body') where
  safe safe := by
    obtain ⟨safeValue, after⟩ := safe_bind.mp safe
    refine safe_bind.mpr ⟨value.safe safeValue, fun ws H₁ run => ?_⟩
    have run := value.backward safeValue run
    obtain ⟨length, safeBody⟩ := after ws H₁ run
    exact ⟨length, (rest ws H₁ run length).safe safeBody⟩
  forward safe run := by
    obtain ⟨safeValue, after⟩ := safe_bind.mp safe
    obtain ⟨i, j, ws, H₁, rfl, run, length, run'⟩ := runsN_bind.mp run
    have plain := runs_iff.mpr ⟨i, run⟩
    obtain ⟨i', lessValue, first⟩ := value.forward safeValue run
    obtain ⟨j', lessBody, second⟩ := (rest ws H₁ plain length).forward (after ws H₁ plain).2 run'
    exact ⟨i' + j' + 2, by omega, runsN_bind.mpr ⟨i', j', ws, H₁, rfl, first, length, second⟩⟩
  backward safe run := by
    obtain ⟨safeValue, after⟩ := safe_bind.mp safe
    obtain ⟨ws, H₁, run, length, run'⟩ := runs_bind.mp run
    have plain := value.backward safeValue run
    exact runs_bind.mpr
      ⟨ws, H₁, plain, length, (rest ws H₁ plain length).backward (after ws H₁ plain).2 run'⟩

/-- A constant that the body does not use can go. -/
theorem refines_drop (covers : Covers P body fv) (unused : ∀ x ∈ xs, ¬fv.Has x) :
    Refines P ρ H (.GrinBind xs (.GrinConstant vs) body) body := by
  have agree : ∀ ws, Agree fv (ρ.bind xs ws) ρ := fun ws x has =>
    Rho.bind_other fun y member same =>
      unused y member ((Hs.Set.has_congr (compare_eq.mpr same)).mpr has)
  constructor
  · intro safe
    obtain ⟨safeValue, after⟩ := safe_bind.mp safe
    obtain ⟨t, first⟩ := safeValue.first
    cases first with
    | constant found => exact covers.safe (agree _) (after _ _ (Steps.one (.constant found))).2
  · intro n ws H' _ run
    obtain ⟨i, j, vs, H₁, rfl, value, _, rest⟩ := runsN_bind.mp run
    obtain ⟨_, rfl⟩ := runs_constant (runs_iff.mpr ⟨i, value⟩)
    exact ⟨j, by omega, covers.runs (agree _) rest⟩
  · intro ws H' safe run
    obtain ⟨safeValue, after⟩ := safe_bind.mp safe
    obtain ⟨t, first⟩ := safeValue.first
    obtain ⟨n, run⟩ := runs_iff.mp run
    cases first with
    | constant found =>
      have value : Runs P ρ (.GrinConstant vs) H _ H := Steps.one (.constant found)
      exact runs_bind.mpr
        ⟨_, _, value, (after _ _ value).1, runs_iff.mpr ⟨n, covers.runs (agree _).symm run⟩⟩

/-- A bind whose body only gives the binders is its value. -/
theorem refines_tail (distinct : (xs.map key).Nodup)
    (same : ∀ ρ, values P ρ us = values P ρ (xs.map .GrinVarValue)) :
    Refines P ρ H (.GrinBind xs e (.GrinConstant us)) e := by
  have body : ∀ {ws H₁}, xs.length = ws.length →
      Runs P (ρ.bind xs ws) (.GrinConstant us) H₁ ws H₁ := fun length =>
    Steps.one (.constant ((same _).trans (values_bound distinct length)))
  constructor
  · exact fun safe => (safe_bind.mp safe).1
  · intro n ws H' _ run
    obtain ⟨i, j, vs, H₁, rfl, value, length, rest⟩ := runsN_bind.mp run
    obtain ⟨rfl, rfl⟩ := (body length).deterministic (runs_iff.mpr ⟨j, rest⟩)
    exact ⟨i, by omega, value⟩
  · intro ws H' safe run
    have length := ((safe_bind.mp safe).2 ws H' run).1
    exact runs_bind.mpr ⟨ws, H', run, length, body length⟩

end Grin
