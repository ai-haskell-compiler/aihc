import Grin.EqualCode

/-!
# The correctness property

`Refines` compares a source with a target. Its statement uses only the machine
and the relation between heaps. The evaluator with a limit is a tool for the
proof.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-- Two results are the same when a relation between the addresses connects
them. Related literals are equal. Related cells have the same form and related
fields. The two heaps can have other cells that the results do not reach. -/
def SameResult (ws : List Val) (H : Heap) (ws' : List Val) (H' : Heap) : Prop :=
  ∃ R, HRel R H H' ∧ VRels R ws ws'

/-- A correct target. The premise is that the source has no runtime error. -/
structure Refines (P : Program) (ρ : Rho) (e : GrinExpr) (H : Heap)
    (P' : Program) (ρ' : Rho) (e' : GrinExpr) (H' : Heap) : Prop where
  /-- The target has no runtime error. -/
  safe : Safe P ρ e H → Safe P' ρ' e' H'
  /-- The target has each result of the source. -/
  forward : Safe P ρ e H → ∀ ws H₁, Runs P ρ e H ws H₁ →
    ∃ ws' H₁', Runs P' ρ' e' H' ws' H₁' ∧ SameResult ws H₁ ws' H₁'
  /-- The source has each result of the target. -/
  backward : Safe P ρ e H → ∀ ws' H₁', Runs P' ρ' e' H' ws' H₁' →
    ∃ ws H₁, Runs P ρ e H ws H₁ ∧ SameResult ws H₁ ws' H₁'

/-- An evaluation without a runtime error and without a result. -/
def Diverges (P : Program) (ρ : Rho) (e : GrinExpr) (H : Heap) : Prop :=
  Safe P ρ e H ∧ ∀ ws H', ¬Runs P ρ e H ws H'

theorem Refines.diverges (h : Refines P ρ e H P' ρ' e' H') (safe : Safe P ρ e H) :
    Diverges P ρ e H ↔ Diverges P' ρ' e' H' := by
  constructor
  · rintro ⟨_, none⟩
    exact ⟨h.safe safe, fun ws' H₁' run => let ⟨ws, H₁, run', _⟩ := h.backward safe ws' H₁' run; none ws H₁ run'⟩
  · rintro ⟨_, none⟩
    exact ⟨safe, fun ws H₁ run => let ⟨ws', H₁', run', _⟩ := h.forward safe ws H₁ run; none ws' H₁' run'⟩

variable {P P' : Program} {Inv : Heap → Prop} {R : Rel}

/-- Related evaluations for each limit give the property. -/
theorem refines_of_related
    (h : ∀ n, Related P Inv R (exec P (level P n) ρ e H) (exec P' (level P' n) ρ' e' H')) :
    Refines P ρ e H P' ρ' e' H' where
  safe safe := safe_iff.mpr fun n bad => by
    have related := h n
    have := safe_iff.mp safe n
    rw [bad] at related
    revert this related
    cases exec P (level P n) ρ e H <;> simp [Related]
  forward _ ws H₁ run := by
    obtain ⟨n, source⟩ := runs_iff.mp run
    have related := h n
    rw [source] at related
    cases target : exec P' (level P' n) ρ' e' H' <;> simp only [target, Related] at related
    obtain ⟨R₁, _, conf, results⟩ := related
    exact ⟨_, _, runs_iff.mpr ⟨n, target⟩, R₁, conf.heap, results⟩
  backward safe ws' H₁' run := by
    obtain ⟨n, target⟩ := runs_iff.mp run
    have related := h n
    have safe := safe_iff.mp safe n
    rw [target] at related
    cases source : exec P (level P n) ρ e H <;> simp only [source, Related] at related
    · obtain ⟨R₁, _, conf, results⟩ := related
      exact ⟨_, _, runs_iff.mpr ⟨n, source⟩, R₁, conf.heap, results⟩
    · exact absurd source safe

/-! ## The start of an evaluation -/

/-- The value is a literal, or its address is in the heap. -/
def Val.Inside (H : Heap) : Val → Prop
  | .lit _ => True
  | .loc a => a < H.length

def Cell.Inside (H : Heap) : Cell → Prop
  | .node _ ws | .susp _ ws => ∀ w ∈ ws, Val.Inside H w
  | .ind a => a < H.length
  | _ => True

/-- No pointer leaves the heap. -/
structure Closed (P : Program) (ρ : Rho) (H : Heap) : Prop where
  cells : ∀ c ∈ H, c.Inside H
  globals : ∀ g w, P.globals g = some w → w.Inside H
  variables : ∀ k w, ρ k = some w → w.Inside H

/-- Each address of the heap is related to itself. -/
def Same (H : Heap) : Rel := fun a b => a = b ∧ a < H.length

theorem Val.Inside.same {w : Val} (h : w.Inside H) : VRel (Same H) w w := by
  cases w with
  | lit => rfl
  | loc => exact ⟨rfl, h⟩

theorem same_values {ws : List Val} (h : ∀ w ∈ ws, w.Inside H) : VRels (Same H) ws ws := by
  induction ws with
  | nil => trivial
  | cons w ws ih => exact ⟨(h w (.head _)).same, ih fun v member => h v (.tail _ member)⟩

theorem Closed.conf (h : Closed P ρ H) (inv : Inv H) : Conf P Inv (Same H) H H where
  heap := by
    constructor
    · rintro a b ⟨rfl, inside⟩
      have := h.cells H[a] (List.getElem_mem inside)
      refine ⟨H[a], H[a], List.getElem?_eq_getElem inside, List.getElem?_eq_getElem inside, ?_⟩
      revert this
      cases H[a] <;> intro this
      · exact ⟨rfl, same_values this⟩
      · exact ⟨rfl, same_values this⟩
      · exact ⟨rfl, this⟩
      · trivial
      · trivial
    · rintro a b b' _ ⟨rfl, _⟩ ⟨rfl, _⟩ _ _; rfl
    · rintro a a' b _ ⟨rfl, _⟩ ⟨rfl, _⟩ _ _; rfl
  globals g w found := (h.globals g w found).same
  inv := inv

theorem Closed.variables_same (h : Closed P ρ H) : ERel (Same H) K ρ ρ :=
  fun k _ w found => ⟨w, found, (h.variables k w found).same⟩

end Grin
