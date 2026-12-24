import GHC.Internal.Data.Foldable
import GHC.Internal.Foldable

/-!
# Termination of the generated functions

A generated function can call itself on each element of a list, through
`foldMap` or `all`. These rules tell Lean that the element is in the list.
Lean has the same rules for `List.map`. All of them are theorems and tactics,
so this file does not add to the trusted base.
-/

namespace Hs

open GHC.Internal

/-- The meaning of `foldMap` on a list. -/
theorem foldMap_eq {α β : Type} [Append β] [EmptyCollection β] (f : α → β) (list : List α) :
    Foldable.foldMap f list = List.foldr (fun element rest => f element ++ rest) ∅ list := by
  induction list with
  | nil => rfl
  | cons element rest ih => exact congrArg (f element ++ ·) ih

/-- The meaning of `all` on a list. -/
theorem all_eq {α : Type} (p : α → Bool) (list : List α) : Data.Foldable.all p list = List.all list p := by
  induction list with
  | nil => rfl
  | cons element rest ih => exact congrArg (p element && ·) ih

@[wf_preprocess] theorem foldMap_wfParam {α β : Type} [Append β] [EmptyCollection β]
    {list : List α} {f : α → β} : Foldable.foldMap f (wfParam list) = Foldable.foldMap f list.attach.unattach := by
  simp [wfParam]

@[wf_preprocess] theorem foldMap_unattach {α β : Type} [Append β] [EmptyCollection β]
    {P : α → Prop} {list : List (Subtype P)} {f : α → β} :
    Foldable.foldMap f list.unattach = Foldable.foldMap (fun ⟨x, _h⟩ => binderNameHint x f <| f (wfParam x)) list := by
  simp only [foldMap_eq, List.unattach, List.foldr_map]; rfl

@[wf_preprocess] theorem all_wfParam {α : Type} {list : List α} {p : α → Bool} :
    Data.Foldable.all p (wfParam list) = Data.Foldable.all p list.attach.unattach := by
  simp [wfParam]

@[wf_preprocess] theorem all_unattach {α : Type} {P : α → Prop} {list : List (Subtype P)}
    {p : α → Bool} :
    Data.Foldable.all p list.unattach = Data.Foldable.all (fun ⟨x, _h⟩ => binderNameHint x p <| p (wfParam x)) list := by
  simp only [all_eq, List.unattach, List.all_map]; rfl

/-- Show that the argument of a recursive call is smaller. The argument is a
part of the pattern, or it is a field of an element of a list. -/
macro "hs_decreasing" : tactic =>
  `(tactic|
    first
    | (simp_wf; simp only [Prod.lex_def]; omega)
    | (simp_wf; omega)
    | (simp_wf
       have smaller := List.sizeOf_lt_of_mem ‹_ ∈ _›
       simp only [Prod.lex_def]
       omega)
    | (simp_wf
       rename_i element member
       have smaller := List.sizeOf_lt_of_mem member
       cases element
       simp only [Prod.lex_def] at *
       simp at *
       omega))


end Hs
