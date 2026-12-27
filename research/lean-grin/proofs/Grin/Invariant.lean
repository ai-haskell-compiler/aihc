import Fc.Aihc.Grin.Simplify
import Grin.Heap
import Grin.Scope

/-!
# What the simplifier knows

The simplifier carries an `Env`. The fields `envKnown`, `envEvaluated`,
`envPointers`, and `envStatics` make claims about the values of variables and
globals. `EnvOK` says that these claims are true for one environment and one
heap. This is always the heap of the source program.

* `isEvaluated_whnf`: the test of the rule for `eval` is correct.
* `EnvOK.later`: the claims stay true when the heap changes.
* `bindResults_ok`: the claims that a bind adds are true.

`EnvIn` says that the sets and the maps of an `Env` are correct trees, and that
their variables are in scope.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P : Program}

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

/-- The cell at an address holds this node, or it held this node when the node
is a thunk. -/
def NodeAt (H : Heap) (a : Addr) (tag : Tag) (ws : List Val) : Prop :=
  ∃ c, H[a]? = some c ∧ (storedCell tag ws).Later c

/-- A value in weak-head normal form: a literal, or a pointer that points
directly at a node. A pointer at an indirection is not in this form. -/
def Whnf (H : Heap) : Val → Prop
  | .lit _ => True
  | .loc a => ∃ tag ws, H[a]? = some (.node tag ws)

/-- The claim that a value points at a known node. -/
def Points (P : Program) (H : Heap) (ρ : Rho) (v : GrinValue) (n : GrinNode) : Prop :=
  ∃ a ws, value P ρ v = some (.loc a) ∧ values P ρ (items (grinNodeFields n)) = some ws ∧
    NodeAt H a (tagOf (grinNodeTag n)) ws

/-- The keys of `envPointers`: a constructor and the variables of its fields. -/
abbrev PointerKey := GHC.Tuple.Tuple2 Data.Text.Internal.Text (GHC.Types.«[]» GrinVar)

def pointerOrder : PointerKey → PointerKey → Ordering := pairOrder textOrder (listOrder varOrder)

instance : Std.TransCmp pointerOrder := inferInstanceAs (Std.TransCmp (pairOrder textOrder (listOrder varOrder)))

theorem pointer_orders : Orders «$dOrd$2» pointerOrder := pair_orders text_orders (list_orders grinVar_orders)

/-- The node that a key of `envPointers` describes. -/
def pointerNode (k : PointerKey) : GrinNode :=
  .GrinNode (.GrinConstructor (pairValue k).1 0) (haskell ((items (pairValue k).2).map .GrinVarValue))

/-- The sets and maps of an `Env` are correct. Its claims name only variables in
scope, and the static nodes name no variables. A node has fewer fields than
`limit`, because the code compares the numbers of fields as machine integers. -/
structure EnvIn (env : Env) (S : Scope) : Prop where
  knownGood : GoodMap varOrder (envKnown env)
  evaluatedIn : SetIn S (envEvaluated env)
  pointersGood : GoodMap pointerOrder (envPointers env)
  pointerVars : SetIn S (envPointerVars env)
  staticsGood : GoodMap textOrder (envStatics env)
  known : ∀ x n, (envKnown env).get varOrder x = some n →
    key x ∈ S ∧ (∀ v ∈ items (grinNodeFields n), ValueIn S v) ∧ (items (grinNodeFields n)).length < limit
  pointers : ∀ k y, (envPointers env).get pointerOrder k = some y → key y ∈ S ∧ ∀ x ∈ items (pairValue k).2, key x ∈ S
  statics : ∀ name n, (envStatics env).get textOrder name = some n →
    (∀ v ∈ items (grinNodeFields n), ValueIn [] v) ∧ (items (grinNodeFields n)).length < limit

/-- Each static node is at the address of its global. -/
def StaticsOK (P : Program) (statics : Data.Map.Internal.Map Data.Text.Internal.Text GrinNode) (H : Heap) : Prop :=
  ∀ name n, statics.get textOrder name = some n → Points P H Rho.empty (.GrinGlobalValue name) n

/-- The claims of an `Env` are true. -/
structure EnvOK (P : Program) (env : Env) (ρ : Rho) (H : Heap) : Prop where
  known : ∀ x n, (envKnown env).get varOrder x = some n → Points P H ρ (.GrinVarValue x) n
  evaluated : ∀ k, In (envEvaluated env) k → ∃ w, ρ k = some w ∧ Whnf H w
  pointers : ∀ k y, (envPointers env).get pointerOrder k = some y → Points P H ρ (.GrinVarValue y) (pointerNode k)
  statics : StaticsOK P (envStatics env) H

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

/-- The node that the claims give for an operand. -/
def knownAt (env : Env) : GrinValue → Option GrinNode
  | .GrinVarValue x => (envKnown env).get varOrder x
  | .GrinGlobalValue name => (envStatics env).get textOrder name
  | .GrinLitValue _ => none

theorem knownNode_eq (inside : EnvIn env S) (v : GrinValue) : knownNode env v = some (maybe (knownAt env v)) := by
  cases v with
  | GrinVarValue x => exact inside.knownGood.lookup grinVar_orders
  | GrinGlobalValue name => exact inside.staticsGood.lookup text_orders
  | GrinLitValue l => rfl

theorem knownNode_points (ok : EnvOK P env ρ H) (h : knownAt env v = some n) : Points P H ρ v n := by
  cases v with
  | GrinVarValue x => exact ok.known x n h
  | GrinGlobalValue name => exact (ok.statics name n h).mono (by simp [Rho.empty])
  | GrinLitValue l => simp [knownAt] at h

theorem isValueNode_whnf (h : NodeAt H a (tagOf (grinNodeTag n)) ws) (isValue : isValueNode n = .True) :
    H[a]? = some (.node (tagOf (grinNodeTag n)) ws) := by
  obtain ⟨c, cell, stored⟩ := h
  revert isValue stored
  unfold isValueNode
  cases grinNodeTag n <;> simp_all [storedCell, Cell.Later, tagOf]

/-- The two reasons for which `isEvaluated` accepts a value. -/
def EvaluatedAt (env : Env) (v : GrinValue) : Prop :=
  (∃ n, knownAt env v = some n ∧ isValueNode n = .True) ∨ ∃ x, v = .GrinVarValue x ∧ In (envEvaluated env) (key x)

/-- `isEvaluated` always has an answer. Only this proof depends on the form of
the generated code. -/
theorem isEvaluated_eq (inside : EnvIn env S) (v : GrinValue) :
    ∃ answer, isEvaluated env v = some (boolean answer) ∧ (answer = true → EvaluatedAt env v) := by
  unfold isEvaluated
  simp only [knownNode_eq inside, Option.bind_some]
  cases found : knownAt env v with
  | some n =>
    cases value : isValueNode n with
    | True => exact ⟨true, congrArg some value, fun _ => .inl ⟨n, found, value⟩⟩
    | False => exact ⟨false, congrArg some value, by simp⟩
  | none =>
    cases v with
    | GrinVarValue x =>
      obtain ⟨answer, eq, iff⟩ := inside.evaluatedIn.member x
      exact ⟨answer, eq, fun yes => .inr ⟨x, rfl, iff.mp yes⟩⟩
    | _ => exact ⟨false, rfl, by simp⟩

theorem EvaluatedAt.whnf (ok : EnvOK P env ρ H) (h : EvaluatedAt env v) : ∃ w, value P ρ v = some w ∧ Whnf H w := by
  rcases h with ⟨n, known, isValue⟩ | ⟨x, rfl, has⟩
  · obtain ⟨a, ws, pointer, fields, node⟩ := knownNode_points ok known
    exact ⟨_, pointer, _, _, isValueNode_whnf node isValue⟩
  · exact ok.evaluated _ has

/-- The test `isEvaluated` is correct: the value is in weak-head normal form. -/
theorem isEvaluated_whnf (inside : EnvIn env S) (ok : EnvOK P env ρ H) (h : isEvaluated env v = some .True) :
    ∃ w, value P ρ v = some w ∧ Whnf H w := by
  obtain ⟨answer, eq, reason⟩ := isEvaluated_eq inside v
  rw [eq, Option.some.injEq, boolean_true] at h
  exact (reason h).whnf ok

end Grin
