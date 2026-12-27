import Grin.Semantics

/-!
# How the heap can change

A cell with a constructor or a closure never changes. A thunk changes when an
evaluation enters it, and it never becomes a thunk again. These two facts let
the simplifier keep what it knows about a pointer.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-- The contents that a cell can have later. -/
def Cell.Later : Cell → Cell → Prop
  | .node tag ws, later => later = .node tag ws
  | .susp f ws, later => later = .susp f ws ∨ ∀ g vs, later ≠ .susp g vs
  | _, later => ∀ g vs, later ≠ .susp g vs

/-- `H.Later H'`: the heap `H` can become the heap `H'`. -/
def Heap.Later (H H' : Heap) : Prop :=
  ∀ (a : Nat) (c : Cell), H[a]? = some c → ∃ c' : Cell, H'[a]? = some c' ∧ c.Later c'

/-- An assumption about the primitive operations: they do not change a node
and they do not make a thunk again. -/
def Program.PrimsKeepNodes (P : Program) : Prop :=
  ∀ name ws H rs H', P.prim name ws H = some (rs, H') → Heap.Later H H'

theorem Cell.Later.refl (c : Cell) : c.Later c := by
  cases c <;> simp [Cell.Later]

theorem Cell.Later.trans {c₁ c₂ c₃ : Cell} (h : c₁.Later c₂) (h' : c₂.Later c₃) : c₁.Later c₃ := by
  cases c₁ <;> cases c₂ <;> simp_all [Cell.Later]

theorem Heap.Later.refl (H : Heap) : Heap.Later H H := fun _ c h => ⟨c, h, .refl c⟩

theorem Heap.Later.trans (h : Heap.Later H₁ H₂) (h' : Heap.Later H₂ H₃) : Heap.Later H₁ H₃ := by
  intro a c cell
  obtain ⟨c', cell', first⟩ := h a c cell
  obtain ⟨c'', cell'', second⟩ := h' a c' cell'
  exact ⟨c'', cell'', first.trans second⟩

theorem Heap.Later.set {H : Heap} (old : H[a]? = some c) (h : c.Later c') :
    Heap.Later H (H.set a c') := by
  intro b d cell
  by_cases same : a = b
  · subst same
    have inside : a < H.length := (List.getElem?_eq_some_iff.mp old).1
    cases old.symm.trans cell
    exact ⟨c', by simp [inside], h⟩
  · exact ⟨d, by simpa [List.getElem?_set_ne same] using cell, .refl d⟩

theorem Heap.Later.append (H extra : Heap) : Heap.Later H (H ++ extra) := by
  intro a c cell
  have inside : a < H.length := (List.getElem?_eq_some_iff.mp cell).1
  exact ⟨c, by simpa [List.getElem?_append_left inside] using cell, .refl c⟩

theorem Step.later (prims : P.PrimsKeepNodes) (h : Step P s t) : Heap.Later s.heap t.heap := by
  cases h
  case store => exact .append _ _
  case prim found => exact prims _ _ _ _ _ found
  case forceThunk cell _ _ => exact .set cell (.inr (by simp))
  case update cell => exact .set cell (by simp [Cell.Later])
  case singleThunk cell _ _ => exact .set cell (.inr (by simp))
  all_goals exact .refl _

theorem Steps.later (prims : P.PrimsKeepNodes) (h : Steps P s t) : Heap.Later s.heap t.heap := by
  induction h with
  | refl => exact .refl _
  | step first _ ih => exact (first.later prims).trans ih

end Grin
