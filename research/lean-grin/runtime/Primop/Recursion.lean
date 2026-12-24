import Primop

/-!
# Rules for recursive functions

Lean accepts a recursive function with `partial_fixpoint` when each step of the
function keeps the order of partial results. These theorems tell Lean how the
generated code keeps the order. Lean checks them, so this file is not trusted.
-/

open Lean.Order
universe u v w

@[partial_fixpoint_monotone]
theorem Option.bind_monotone {α : Type u} {β : Type v} {γ : Sort w} [PartialOrder γ]
    (f : γ → Option α) (g : γ → α → Option β) (hf : monotone f) (hg : monotone g) :
    monotone (fun x => Option.bind (f x) (g x)) := by
  intro x y h
  have h1 := hf x y h
  have h2 := hg x y h
  show Option.bind (f x) (g x) ⊑ Option.bind (f y) (g y)
  generalize f x = a at h1 ⊢
  generalize f y = b at h1 ⊢
  cases h1 with
  | bot => exact FlatOrder.rel.bot
  | refl => cases a with
    | none => exact FlatOrder.rel.refl
    | some value => exact h2 value

/-- A `let` whose value uses the function that the definition defines. -/
@[inline] def share {α : Type u} {β : Type v} (value : α) (use : α → β) : β := use value

@[partial_fixpoint_monotone]
theorem share_monotone {α : Type u} {β : Type v} {γ : Sort w} [PartialOrder α] [PartialOrder β] [PartialOrder γ]
    (f : γ → α) (g : γ → α → β) (hf : monotone f) (hg : ∀ value, monotone (fun x => g x value))
    (use : ∀ x, monotone (g x)) : monotone (fun x => share (f x) (g x)) := by
  intro x y h
  exact PartialOrder.rel_trans (use x _ _ (hf x y h)) (hg _ x y h)

/-- The order of two values that the program can ignore. -/
instance {α : Type u} : PartialOrder (Lazy α) where
  rel left right := left.force ⊑ right.force
  rel_refl := PartialOrder.rel_refl
  rel_trans := PartialOrder.rel_trans
  rel_antisymm h h' := congrArg (fun value => Thunk.mk fun _ => value) (PartialOrder.rel_antisymm h h')

@[partial_fixpoint_monotone]
theorem Lazy.delay_monotone {α : Type u} {γ : Sort w} [PartialOrder γ] (f : γ → Unit → Option α) (h : monotone f) :
    monotone (fun x => Lazy.delay (f x)) := fun x y order => h x y order ()

@[partial_fixpoint_monotone]
theorem Lazy.force_monotone {α : Type u} {γ : Sort w} [PartialOrder γ] (f : γ → Lazy α) (h : monotone f) :
    monotone (fun x => Lazy.force (f x)) := fun x y order => h x y order
