import Grin.Equality
import Grin.Run
import Grin.Semantics

/-!
# An evaluator with a limit

The machine takes small steps. A proof about two programs is easier with a
function that gives the result of an expression. `exec` is this function.

A GRIN program can run for ever, so the function has a limit. The limit
decreases when the evaluation enters a function or follows an indirection.
The function gives `timeout` when the limit is zero.

`runs_iff` and `safe_iff` prove that the function and the machine agree. The
theorems for the reader use only the machine.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-- How an evaluation with a limit ends. -/
inductive Res where
  | ok : List Val → Heap → Res
  | err : Res
  | timeout : Res

def Res.andThen (r : Res) (next : List Val → Heap → Res) : Res :=
  match r with
  | .ok ws H => next ws H
  | .err => .err
  | .timeout => .timeout

/-- The evaluation with a smaller limit. -/
structure Level where
  /-- Evaluate the body of a function. -/
  run : Rho → GrinExpr → Heap → Res
  /-- Evaluate a cell. -/
  force : Addr → Heap → Res

/-- Enter a function with its arguments. -/
def callWith (P : Program) (L : Level) (f : Name) (ws : List Val) (H : Heap) : Res :=
  match P.functions f with
  | some (parameters, body) =>
    if parameters.length = ws.length then L.run (Rho.empty.bind parameters ws) body H else .err
  | none => .err

/-- Write the result of a thunk into its cell. -/
def updateWith (L : Level) (a : Addr) (ws : List Val) (H : Heap) : Res :=
  match ws, H[a]? with
  | [.loc b], some .blackhole => L.force a (H.set a (.ind b))
  | _, _ => .err

def forceWith (P : Program) (L : Level) (a : Addr) (H : Heap) : Res :=
  match H[a]? with
  | some (.node _ _) => .ok [.loc a] H
  | some (.ind b) => L.force b H
  | some (.susp f ws) => (callWith P L f ws (H.set a .blackhole)).andThen (updateWith L a)
  | _ => .err

/-- The result of a single-entry evaluation must be a literal or a node. -/
def singleResult (ws : List Val) (H : Heap) : Res :=
  match ws with
  | [.lit l] => .ok [.lit l] H
  | [.loc a] =>
    match H[a]? with
    | some (.node _ _) => .ok [.loc a] H
    | _ => .err
  | _ => .err

def evalWith (P : Program) (L : Level) (mode : GrinEvalUpdate) (w : Val) (H : Heap) : Res :=
  match w with
  | .lit l => .ok [.lit l] H
  | .loc a =>
    match mode, H[a]? with
    | .EvalSingleEntry, some (.susp f ws) => (callWith P L f ws (H.set a .entered)).andThen singleResult
    | _, _ => forceWith P L a H

theorem fetched_iff : fetched tag c = some ws ↔ c = storedCell tag ws := by
  constructor
  · intro h
    cases c <;> cases tag <;> simp_all [fetched, storedCell, sameTag_iff]
  · rintro rfl
    cases tag <;> simp [fetched, storedCell, sameTag_iff]

mutual
/-- The evaluation of an expression. `L` evaluates the functions and the cells
that the expression enters. -/
def exec (P : Program) (L : Level) (ρ : Rho) (e : GrinExpr) (H : Heap) : Res :=
  match e with
  | .GrinConstant vs =>
    match values P ρ (items vs) with
    | some ws => .ok ws H
    | none => .err
  | .GrinBind xs e body =>
    (exec P L ρ e H).andThen fun ws H₁ =>
      if (items xs).length = ws.length then exec P L (ρ.bind (items xs) ws) body H₁ else .err
  | .GrinStore n =>
    match values P ρ (items (grinNodeFields n)) with
    | some ws => .ok [.loc H.length] (H ++ [storedCell (tagOf (grinNodeTag n)) ws])
    | none => .err
  | .GrinFetch tag v =>
    match value P ρ v with
    | some (.loc a) =>
      match H[a]?.bind (fetched (tagOf tag)) with
      | some ws => .ok ws H
      | none => .err
    | _ => .err
  | .GrinCall _ f vs =>
    match values P ρ (items vs) with
    | some ws => callWith P L (nameOf f) ws H
    | none => .err
  | .GrinPrimitiveCall _ name vs =>
    match values P ρ (items vs) with
    | some ws =>
      match P.prim (nameOf name) ws H with
      | some (rs, H₁) => .ok rs H₁
      | none => .err
    | none => .err
  | .GrinEval mode _ v =>
    match value P ρ v with
    | some w => evalWith P L mode w H
    | none => .err
  | .GrinCase v binder alternatives =>
    match value P ρ v with
    | some w =>
      match inspect H w with
      | some i => execAlts P L (ρ.set binder w) w i alternatives H
      | none => .err
    | none => .err
  | _ => .err
termination_by structural e

/-- The evaluation of the first alternative that matches. -/
def execAlts (P : Program) (L : Level) (ρ : Rho) (w : Val) (i : Inspected) (alternatives : GHC.Types.«[]» GrinAlt)
    (H : Heap) : Res :=
  match alternatives with
  | .«[]» => .err
  | .«:» alternative rest =>
    match matchAlt w i alternative with
    | some fields => execAlt P L (ρ.bind (items (grinAltBinders alternative)) fields) alternative H
    | none => execAlts P L ρ w i rest H
termination_by structural alternatives

def execAlt (P : Program) (L : Level) (ρ : Rho) (alternative : GrinAlt) (H : Heap) : Res :=
  match alternative with
  | .GrinAlt _ _ rhs => exec P L ρ rhs H
termination_by structural alternative
end

/-- The evaluation with a limit of `n`. -/
def level (P : Program) : Nat → Level
  | 0 => ⟨fun _ _ _ => .timeout, fun _ _ => .timeout⟩
  | n + 1 => ⟨exec P (level P n), forceWith P (level P n)⟩

/-! ## The evaluator and the machine agree -/

variable {P : Program}

/-- What the machine does from the state `s` when the evaluator gives `r`.
A timeout means that the machine takes at least `n` steps. -/
def Meets (P : Program) (n : Nat) (s : State) (K : Stack) (r : Res) : Prop :=
  match r with
  | .ok ws H => Steps P s ⟨.ret ws, K, H⟩
  | .err => ∃ t, Steps P s t ∧ Stuck P t
  | .timeout => ∃ m t, n ≤ m ∧ StepsN P m s t

theorem Meets.steps (first : Steps P s t) (h : Meets P n t K r) : Meets P n s K r := by
  cases r with
  | ok ws H => exact first.trans h
  | err => exact let ⟨u, steps, stuck⟩ := h; ⟨u, first.trans steps, stuck⟩
  | timeout =>
    obtain ⟨m, u, less, steps⟩ := h
    obtain ⟨k, first⟩ := steps_iff.mp first
    exact ⟨k + m, u, by omega, first.trans steps⟩

theorem Meets.step (first : Step P s t) (h : Meets P n t K r) : Meets P (n + 1) s K r := by
  cases r with
  | ok ws H => exact Steps.step first h
  | err => exact let ⟨u, steps, stuck⟩ := h; ⟨u, Steps.step first steps, stuck⟩
  | timeout => exact let ⟨m, u, less, steps⟩ := h; ⟨m + 1, u, by omega, StepsN.step first steps⟩

theorem Meets.andThen (h : Meets P n s K r) (next : ∀ ws H, Meets P n ⟨.ret ws, K, H⟩ K' (f ws H)) :
    Meets P n s K' (r.andThen f) := by
  cases r with
  | ok ws H => exact .steps h (next ws H)
  | err => exact h
  | timeout => exact h

/-- A state that is not final and has no step. -/
theorem Meets.stuck (notFinal : ¬Final s) (none : ∀ t, ¬Step P s t) : Meets P n s K .err :=
  ⟨s, .refl, notFinal, none⟩

theorem not_final_run : ¬Final ⟨.run ρ e, K, H⟩ := by rintro ⟨_, _, same⟩; simp at same
theorem not_final_force : ¬Final ⟨.force a, K, H⟩ := by rintro ⟨_, _, same⟩; simp at same
theorem not_final_frame : ¬Final ⟨c, frame :: K, H⟩ := by rintro ⟨_, _, same⟩; simp at same

/-- The machine agrees with a level. -/
structure Adequate (P : Program) (n : Nat) (L : Level) : Prop where
  run : ∀ ρ e K H, Meets P n ⟨.run ρ e, K, H⟩ K (L.run ρ e H)
  force : ∀ a K H, Meets P n ⟨.force a, K, H⟩ K (L.force a H)

theorem updateWith_meets (L : Adequate P n l) (a : Addr) (ws : List Val) (K : Stack) (H : Heap) :
    Meets P (n + 1) ⟨.ret ws, .update a :: K, H⟩ K (updateWith l a ws H) := by
  unfold updateWith
  split
  · next cell => exact .step (.update cell) (L.force _ _ _)
  · next other =>
    refine .stuck not_final_frame fun t step => ?_
    cases step
    next cell => exact other _ rfl cell

theorem forceWith_meets (L : Adequate P n l) (a : Addr) (K : Stack) (H : Heap) :
    Meets P (n + 1) ⟨.force a, K, H⟩ K (forceWith P l a H) := by
  unfold forceWith
  split
  · next cell => exact Steps.one (.forceNode cell)
  · next cell => exact .step (.forceInd cell) (L.force _ _ _)
  · next f ws cell =>
    unfold callWith
    split
    · next parameters body code =>
      split
      · next length =>
        exact .andThen (.step (.forceThunk cell code length) (L.run _ _ _ _)) (updateWith_meets L a · K)
      · next length =>
        refine .stuck not_final_force fun t step => ?_
        cases step <;> simp_all
    · next code =>
      refine .stuck not_final_force fun t step => ?_
      cases step <;> simp_all
  · next noNode noInd noThunk =>
    refine .stuck not_final_force fun t step => ?_
    cases step <;> simp_all

theorem singleResult_meets (ws : List Val) (K : Stack) (H : Heap) :
    Meets P n ⟨.ret ws, .single :: K, H⟩ K (singleResult ws H) := by
  unfold singleResult
  repeat' split
  · exact Steps.one .singleLit
  · next cell => exact Steps.one (.singleLoc cell)
  all_goals
    refine .stuck not_final_frame fun t step => ?_
    cases step <;> simp_all

theorem evalWith_meets (L : Adequate P n l) (found : value P ρ v = some w) (K : Stack) (H : Heap) :
    Meets P (n + 1) ⟨.run ρ (.GrinEval mode rep v), K, H⟩ K (evalWith P l mode w H) := by
  unfold evalWith
  split
  · exact Steps.one (.evalLit found)
  · next a =>
    split
    · next cell =>
      unfold callWith
      split
      · next parameters body code =>
        split
        · next length =>
          exact .andThen (.step (.singleThunk found cell code length) (L.run _ _ _ _))
            (singleResult_meets · K)
        · next length =>
          refine .stuck not_final_run fun t step => ?_
          cases step <;> grind
      · next code =>
        refine .stuck not_final_run fun t step => ?_
        cases step <;> grind
    · next given _ _ other =>
      cases given with
      | EvalUpdate => exact .steps (.one (.eval found)) (forceWith_meets L _ K H)
      | EvalSingleEntry =>
        cases cell : H[a]? with
        | none =>
          simp only [forceWith, cell]
          refine .stuck not_final_run fun t step => ?_
          cases step <;> grind
        | some c =>
          exact .steps (.one (.singleOther found cell fun f ws same => other f ws rfl (same ▸ cell)))
            (forceWith_meets L _ K H)

theorem execAlts_select (alternatives : GHC.Types.«[]» GrinAlt) : execAlts P l ρ w i alternatives H =
    match select w i (items alternatives) with
    | some (alternative, fields) =>
      exec P l (ρ.bind (items (grinAltBinders alternative)) fields) (grinAltRhs alternative) H
    | none => .err := by
  induction alternatives with
  | «[]» => simp [execAlts, select, items]
  | «:» alternative rest ih =>
    rw [execAlts, items, select]
    split
    · next found => simp only [found]; cases alternative; rw [execAlt]; rfl
    · next found => simp only [found]; exact ih

theorem select_mem (h : select w i alternatives = some (alternative, fields)) : alternative ∈ alternatives := by
  induction alternatives with
  | nil => simp [select] at h
  | cons first rest ih =>
    simp only [select] at h
    split at h
    · cases h; exact .head _
    · exact .tail _ (ih h)

theorem smaller_item {a : Type} [SizeOf a] {x : a} {list : GHC.Types.«[]» a} (member : x ∈ items list) : sizeOf x < sizeOf list := by
  induction list with
  | «[]» => simp [items] at member
  | «:» y rest ih =>
    simp only [items, List.mem_cons] at member
    rcases member with rfl | member
    · simp; omega
    · have := ih member; simp; omega

theorem smaller_rhs {alternatives : GHC.Types.«[]» GrinAlt} (member : alternative ∈ items alternatives) :
    sizeOf (grinAltRhs alternative) < sizeOf alternatives := by
  have := smaller_item member
  cases alternative
  simp [grinAltRhs] at this ⊢
  omega

theorem exec_meets (L : Adequate P n l) : ∀ (e : GrinExpr) (ρ : Rho) (K : Stack) (H : Heap),
    Meets P (n + 1) ⟨.run ρ e, K, H⟩ K (exec P l ρ e H) := by
  have wrong : ∀ {ρ e K H}, (∀ t, ¬Step P ⟨.run ρ e, K, H⟩ t) →
      Meets P (n + 1) ⟨.run ρ e, K, H⟩ K .err := fun none => .stuck not_final_run none
  intro e
  -- An expression is larger than the right side of its alternatives.
  induction h : sizeOf e using Nat.strongRecOn generalizing e with
  | _ size ih =>
    intro ρ K H
    cases e
    case GrinConstant vs =>
      rw [exec]
      split
      · next found => exact Steps.one (.constant found)
      · next none => exact wrong fun t step => by cases step; simp_all
    case GrinBind xs e body =>
      rw [exec]
      refine .steps (.one .bind) (.andThen (ih _ (by simp at h; omega) e rfl ρ _ H) fun ws H₁ => ?_)
      split
      · next length => exact .steps (.one (.bound length)) (ih _ (by simp at h; omega) body rfl _ K H₁)
      · next length =>
        refine .stuck not_final_frame fun t step => ?_
        cases step; contradiction
    case GrinStore node =>
      rw [exec]
      split
      · next found => exact Steps.one (.store found)
      · next none => exact wrong fun t step => by cases step; simp_all
    case GrinFetch tag v =>
      rw [exec]
      split
      · next a found =>
        split
        · next ws read =>
          obtain ⟨c, cell, read⟩ := Option.bind_eq_some_iff.mp read
          exact Steps.one (.fetch found (fetched_iff.mp read ▸ cell))
        · next none =>
          refine wrong fun t step => ?_
          cases step with
          | fetch found' cell =>
            rw [found] at found'
            cases found'
            simp [cell, fetched_iff.mpr rfl] at none
      · next none =>
        refine wrong fun t step => ?_
        cases step with
        | fetch found cell => exact none _ found
    case GrinCall rep f vs =>
      rw [exec]
      split
      · next found =>
        unfold callWith
        split
        · next code =>
          split
          · next length => exact .step (.call found code length) (L.run _ _ _ _)
          · next length => exact wrong fun t step => by cases step; simp_all
        · next code => exact wrong fun t step => by cases step; simp_all
      · next none => exact wrong fun t step => by cases step; simp_all
    case GrinPrimitiveCall =>
      rw [exec]
      split
      · next found =>
        split
        · next result => exact Steps.one (.prim found result)
        · next none => exact wrong fun t step => by cases step; simp_all
      · next none => exact wrong fun t step => by cases step; simp_all
    case GrinEval =>
      rw [exec]
      split
      · next found => exact evalWith_meets L found K H
      · next none => exact wrong fun t step => by cases step <;> simp_all
    case GrinCase v binder alternatives =>
      rw [exec]
      split
      · next w found =>
        split
        · next i seen =>
          rw [execAlts_select]
          split
          · next alternative fields selected =>
            have member : alternative ∈ items alternatives := select_mem selected
            have smaller : sizeOf (grinAltRhs alternative) < size := by
              have := smaller_rhs member
              simp at h
              omega
            exact .steps (.one (.case found seen selected)) (ih _ smaller _ rfl _ K H)
          · next none => exact wrong fun t step => by cases step; simp_all
        · next none => exact wrong fun t step => by cases step; simp_all
      · next none => exact wrong fun t step => by cases step; simp_all
    all_goals
      simp only [exec]
      exact wrong fun t step => by cases step

theorem level_adequate : ∀ n, Adequate P n (level P n)
  | 0 => ⟨fun _ _ _ _ => ⟨0, _, Nat.le_refl _, .refl⟩, fun _ _ _ => ⟨0, _, Nat.le_refl _, .refl⟩⟩
  | n + 1 => ⟨fun ρ e K H => exec_meets (level_adequate n) e ρ K H,
      fun a K H => forceWith_meets (level_adequate n) a K H⟩

/-! ## The two theorems -/

/-- A machine that is at a final state after `n` steps takes no more steps. -/
theorem StepsN.final_bound (h : StepsN P n s t) (final : Final t) (h' : StepsN P m s u) : m ≤ n := by
  induction h generalizing m with
  | refl =>
    cases h' with
    | refl => exact Nat.le_refl _
    | step first _ => exact absurd first final.no_step
  | step first _ ih =>
    cases h' with
    | refl => omega
    | step first' rest =>
      cases first.deterministic first'
      have := ih final rest
      omega

theorem StepsN.stuck_bound (h : StepsN P n s t) (stuck : Stuck P t) (h' : StepsN P m s u) : m ≤ n := by
  induction h generalizing m with
  | refl =>
    cases h' with
    | refl => exact Nat.le_refl _
    | step first _ => exact absurd first (stuck.2 _)
  | step first _ ih =>
    cases h' with
    | refl => omega
    | step first' rest =>
      cases first.deterministic first'
      have := ih stuck rest
      omega

theorem Steps.stuck_not_final (h : Steps P s t) (stuck : Stuck P t) (h' : Steps P s u) : ¬Final u := by
  intro final
  have := h.to_final h' final
  cases this with
  | refl => exact stuck.1 final
  | step first _ => exact stuck.2 _ first

/-- The machine gives a result if and only if the evaluator gives it with a
sufficient limit. -/
theorem runs_iff : Runs P ρ e H ws H' ↔ ∃ n, exec P (level P n) ρ e H = .ok ws H' := by
  constructor
  · intro run
    obtain ⟨n, steps⟩ := steps_iff.mp run
    refine ⟨n, ?_⟩
    have meets := exec_meets (level_adequate (P := P) n) e ρ [] H
    cases result : exec P (level P n) ρ e H with
    | ok ws' H₁ =>
      rw [result] at meets
      obtain ⟨rfl, rfl⟩ := Runs.deterministic run meets
      rfl
    | err =>
      rw [result] at meets
      obtain ⟨t, there, stuck⟩ := meets
      exact absurd ⟨_, _, rfl⟩ (there.stuck_not_final stuck run)
    | timeout =>
      rw [result] at meets
      obtain ⟨m, t, less, longer⟩ := meets
      have := steps.final_bound ⟨_, _, rfl⟩ longer
      omega
  · rintro ⟨n, result⟩
    have meets := exec_meets (level_adequate (P := P) n) e ρ [] H
    rw [result] at meets
    exact meets

/-- The machine has no runtime error if and only if the evaluator gives no
error with each limit. -/
theorem safe_iff : Safe P ρ e H ↔ ∀ n, exec P (level P n) ρ e H ≠ .err := by
  constructor
  · intro safe n result
    have meets := exec_meets (level_adequate (P := P) n) e ρ [] H
    rw [result] at meets
    obtain ⟨t, there, stuck⟩ := meets
    exact safe t there stuck
  · intro noError t steps stuck
    obtain ⟨n, steps'⟩ := steps_iff.mp steps
    have meets := exec_meets (level_adequate (P := P) n) e ρ [] H
    cases result : exec P (level P n) ρ e H with
    | ok ws H₁ =>
      rw [result] at meets
      exact steps.stuck_not_final stuck meets ⟨_, _, rfl⟩
    | err => exact noError n result
    | timeout =>
      rw [result] at meets
      obtain ⟨m, u, less, longer⟩ := meets
      have := steps'.stuck_bound stuck longer
      omega

end Grin
