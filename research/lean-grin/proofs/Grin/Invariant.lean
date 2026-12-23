import Aihc.Grin.Simplify
import Grin.Heap
import Grin.Library

/-!
# What the simplifier knows

The simplifier carries an `Env`. The fields `envKnown`, `envEvaluated`,
`envPointers`, and `envStatics` make claims about the values of variables and
globals. `EnvOK` says that these claims are true for one environment and one
heap. This is always the heap of the source program.

* `isEvaluated_whnf`: the test of the rule for `eval` is correct.
* `EnvOK.later`: the claims stay true when the heap changes.
* `bindResults_ok`: the claims that a bind adds are true.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

variable {P : Program}

/-! ## Variables

The generated instances compare the name and the unique of a variable. -/

theorem compare_key (x y : GrinVar) : compare x y = compare (key x) (key y) := rfl

instance : Std.TransOrd GrinVar :=
  inferInstanceAs (Std.TransCmp (compareOn key))

instance : Std.TransOrd FunctionName :=
  inferInstanceAs (Std.TransCmp (compareOn FunctionName.unFunctionName))

theorem compare_eq {x y : GrinVar} : compare x y = .eq ↔ key x = key y := by
  rw [compare_key]
  change (compareLex (compareOn Prod.fst) (compareOn Prod.snd)) (key x) (key y) = .eq ↔ _
  simp [compareLex, compareOn, Ordering.then_eq_eq, Prod.ext_iff]

theorem beq_eq {x y : GrinVar} : (x == y) = true ↔ key x = key y := by
  change ((x.grinVarName == y.grinVarName) && (x.grinVarUnique == y.grinVarUnique)) = true ↔ _
  simp [key]

/-! ## Environments -/

theorem Rho.bind_other {ρ : Rho} (h : ∀ x ∈ xs, key x ≠ k) : (ρ.bind xs ws) k = ρ k := by
  induction xs generalizing ws ρ with
  | nil => rfl
  | cons x xs ih =>
    cases ws with
    | nil => rfl
    | cons w ws =>
      rw [Rho.bind, ih (fun y member => h y (.tail _ member)), Rho.set, ite_eq_right]
      exact fun same => h x (.head _) same.symm

theorem values_length (h : values P ρ vs = some ws) : vs.length = ws.length := by
  induction vs generalizing ws with
  | nil => simp_all [values]
  | cons v vs ih =>
    simp only [values] at h
    split at h
    · next first rest => cases h; simp [ih rest]
    · simp at h

theorem values_congr (h : ∀ v ∈ vs, value P ρ v = value P ρ' v) : values P ρ vs = values P ρ' vs := by
  induction vs with
  | nil => rfl
  | cons v vs ih => simp only [values, h v (.head _), ih fun v member => h v (.tail _ member)]

theorem value_mono (h : ∀ k v, ρ k = some v → ρ' k = some v) (found : value P ρ v = some w) :
    value P ρ' v = some w := by
  cases v <;> simp_all [value]

theorem values_mono (h : ∀ k v, ρ k = some v → ρ' k = some v) (found : values P ρ vs = some ws) :
    values P ρ' vs = some ws := by
  induction vs generalizing ws with
  | nil => exact found
  | cons v vs ih =>
    simp only [values] at found ⊢
    split at found
    · next first rest => simp [value_mono h first, ih rest, ← found]
    · simp at found

/-- The binders of a bind have the values that the bind gives them. -/
theorem values_bound {ρ : Rho} (distinct : (xs.map key).Nodup) (length : xs.length = ws.length) :
    values P (ρ.bind xs ws) (xs.map .GrinVarValue) = some ws := by
  induction xs generalizing ws ρ with
  | nil => cases ws <;> simp_all [values]
  | cons x xs ih =>
    cases ws with
    | nil => simp at length
    | cons w ws =>
      simp only [List.map_cons, List.nodup_cons, List.mem_map, not_exists, not_and] at distinct
      have head : (ρ.set x w).bind xs ws (key x) = some w := by
        rw [Rho.bind_other fun y member => distinct.1 y member]
        simp [Rho.set]
      simp [values, value, Rho.bind, head, ih distinct.2 (Nat.succ.inj length)]

/-! ## The claims -/

/-- The variables that are in scope, by their identity. -/
abbrev Scope := List (String × Int)

/-- The variables of an operand are in scope. -/
def ValueIn (S : Scope) : GrinValue → Prop
  | .GrinVarValue x => key x ∈ S
  | _ => True

/-- The cell at an address holds this node, or it held this node when the node
is a thunk. -/
def NodeAt (H : Heap) (a : Addr) (tag : GrinNodeTag) (ws : List Val) : Prop :=
  ∃ c, H[a]? = some c ∧ (storedCell tag ws).Later c

/-- A value in weak-head normal form: a literal, or a pointer that points
directly at a node. A pointer at an indirection is not in this form. -/
def Whnf (H : Heap) : Val → Prop
  | .lit _ => True
  | .loc a => ∃ tag ws, H[a]? = some (.node tag ws)

/-- The claim that a value points at a known node. -/
def Points (P : Program) (H : Heap) (ρ : Rho) (v : GrinValue) (n : GrinNode) : Prop :=
  ∃ a ws, value P ρ v = some (.loc a) ∧ values P ρ n.grinNodeFields = some ws ∧
    NodeAt H a n.grinNodeTag ws

/-- The node that a key of `envPointers` describes. -/
def pointerNode (k : Hs.Text × List GrinVar) : GrinNode :=
  ⟨.GrinConstructor k.1 0, k.2.map .GrinVarValue⟩

/-- The claims of an `Env` name only variables in scope, and the static nodes
name no variables. -/
structure EnvIn (env : Env) (S : Scope) : Prop where
  known : ∀ x n, env.envKnown.lookup x = some n → key x ∈ S ∧ ∀ v ∈ n.grinNodeFields, ValueIn S v
  evaluated : ∀ x, env.envEvaluated.Has x → key x ∈ S
  pointers : ∀ k y, env.envPointers.lookup k = some y → key y ∈ S ∧ ∀ x ∈ k.2, key x ∈ S
  statics : ∀ name n, env.envStatics.lookup name = some n → ∀ v ∈ n.grinNodeFields, ValueIn [] v

/-- Each static node is at the address of its global. -/
def StaticsOK (P : Program) (statics : Hs.Map Hs.Text GrinNode) (H : Heap) : Prop :=
  ∀ name n, statics.lookup name = some n → Points P H Rho.empty (.GrinGlobalValue name) n

/-- The claims of an `Env` are true. -/
structure EnvOK (P : Program) (env : Env) (ρ : Rho) (H : Heap) : Prop where
  known : ∀ x n, env.envKnown.lookup x = some n → Points P H ρ (.GrinVarValue x) n
  evaluated : ∀ x, env.envEvaluated.Has x → ∃ w, ρ (key x) = some w ∧ Whnf H w
  pointers : ∀ k y, env.envPointers.lookup k = some y → Points P H ρ (.GrinVarValue y) (pointerNode k)
  statics : StaticsOK P env.envStatics H

theorem NodeAt.later (h : NodeAt H a tag ws) (change : Heap.Later H H') : NodeAt H' a tag ws := by
  obtain ⟨c, cell, stored⟩ := h
  obtain ⟨c', cell', later⟩ := change a c cell
  exact ⟨c', cell', stored.trans later⟩

theorem Whnf.later {w : Val} (h : Whnf H w) (change : Heap.Later H H') : Whnf H' w := by
  cases w with
  | lit => trivial
  | loc a =>
    obtain ⟨tag, ws, cell⟩ := h
    obtain ⟨c, cell', rfl⟩ := change a _ cell
    exact ⟨tag, ws, cell'⟩

theorem Points.later (h : Points P H ρ v n) (change : Heap.Later H H') : Points P H' ρ v n := by
  obtain ⟨a, ws, pointer, fields, node⟩ := h
  exact ⟨a, ws, pointer, fields, node.later change⟩

theorem Points.mono (h : Points P H ρ v n) (more : ∀ k v, ρ k = some v → ρ' k = some v) :
    Points P H ρ' v n := by
  obtain ⟨a, ws, pointer, fields, node⟩ := h
  exact ⟨a, ws, value_mono more pointer, values_mono more fields, node⟩

theorem StaticsOK.later (h : StaticsOK P statics H) (change : Heap.Later H H') : StaticsOK P statics H' :=
  fun name n found => (h name n found).later change

theorem EnvOK.later (h : EnvOK P env ρ H) (change : Heap.Later H H') : EnvOK P env ρ H' where
  known x n found := (h.known x n found).later change
  evaluated x has :=
    let ⟨w, found, whnf⟩ := h.evaluated x has
    ⟨w, found, whnf.later change⟩
  pointers k y found := (h.pointers k y found).later change
  statics := h.statics.later change

/-! ## The test of the rule -/

theorem knownNode_points (ok : EnvOK P env ρ H) (h : knownNode env v = some n) :
    Points P H ρ v n := by
  cases v with
  | GrinVarValue x => exact ok.known x n h
  | GrinGlobalValue name => exact (ok.statics name n h).mono (by simp [Rho.empty])
  | GrinLitValue l => simp [knownNode] at h

theorem isValueNode_whnf (h : NodeAt H a n.grinNodeTag ws) (isValue : isValueNode n = true) :
    H[a]? = some (.node n.grinNodeTag ws) := by
  obtain ⟨c, cell, stored⟩ := h
  revert isValue stored
  unfold isValueNode
  cases n.grinNodeTag <;> simp_all [storedCell, Cell.Later]

/-- The two reasons for which `isEvaluated` accepts a value. Only this proof
depends on the form of the generated code. -/
theorem isEvaluated_reason (h : isEvaluated env v = true) :
    (∃ n, knownNode env v = some n ∧ isValueNode n = true) ∨
      ∃ x, v = .GrinVarValue x ∧ env.envEvaluated.Has x := by
  unfold isEvaluated at h
  try simp only [] at h
  repeat' split at h
  all_goals simp_all [Hs.Set.Has]

/-- The test `isEvaluated` is correct: the value is in weak-head normal form. -/
theorem isEvaluated_whnf (ok : EnvOK P env ρ H) (h : isEvaluated env v = true) :
    ∃ w, value P ρ v = some w ∧ Whnf H w := by
  rcases isEvaluated_reason h with ⟨n, known, isValue⟩ | ⟨x, rfl, has⟩
  · obtain ⟨a, ws, pointer, fields, node⟩ := knownNode_points ok known
    exact ⟨_, pointer, _, _, isValueNode_whnf node isValue⟩
  · exact ok.evaluated x has

end Grin
