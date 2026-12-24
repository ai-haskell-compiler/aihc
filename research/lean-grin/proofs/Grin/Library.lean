import GHC.Internal.Base
import GHC.Internal.Data.Foldable
import GHC.Internal.Foldable
import GHC.Internal.List
import GHC.Internal.Traversable
import Hs.Termination
import Std.Data.TreeMap.Lemmas
import Std.Data.TreeSet.Lemmas

/-!
# Facts about the library functions

The translated list functions give the same results as the list functions of
Lean. The code also uses sets and maps. These lemmas say which elements a set
has and what a map gives for a key. They need an order that is transitive.
Two keys are the same key when `compare` gives `.eq`.
-/

namespace Hs

instance {α β : Type} [Ord α] [Ord β] [Std.TransOrd α] [Std.TransOrd β] :
    Std.TransOrd (α × β) :=
  inferInstanceAs (Std.TransCmp (compareLex (compareOn Prod.fst) (compareOn Prod.snd)))

/-! ## Lists

The generated functions of `aihc-base` have the meaning of the functions of
Lean. -/

section
open GHC.Internal

@[simp] theorem map_eq {α β : Type} (f : α → β) (list : List α) : Base.map f list = List.map f list := by
  induction list with
  | nil => rfl
  | cons _ _ ih => exact congrArg (_ :: ·) ih

@[simp] theorem foldr_eq {α β : Type} (f : α → β → β) (start : β) (list : List α) :
    Foldable.foldr f start list = List.foldr f start list := by
  induction list with
  | nil => rfl
  | cons _ _ ih => exact congrArg (f _) ih

@[simp] theorem foldl'_eq {α β : Type} (f : β → α → β) (start : β) (list : List α) :
    Foldable.foldl' f start list = List.foldl f start list := by
  induction list generalizing start with
  | nil => rfl
  | cons _ _ ih => exact ih _

@[simp] theorem any_eq {α : Type} (p : α → Bool) (list : List α) : Data.Foldable.any p list = List.any list p := by
  induction list with
  | nil => rfl
  | cons _ _ ih => exact congrArg (p _ || ·) ih

@[simp] theorem find_eq {α : Type} (p : α → Bool) (list : List α) : Data.Foldable.find p list = List.find? p list := by
  induction list with
  | nil => rfl
  | cons x xs ih =>
    have step : Data.Foldable.find p (x :: xs) = Data.Foldable.find_choose p x (Data.Foldable.find p xs) := rfl
    rw [step, ih, List.find?_cons]
    simp only [Data.Foldable.find_choose]
    cases p x <;> rfl

@[simp] theorem zip_eq {α β : Type} (left : List α) (right : List β) :
    GHC.Internal.List.zip left right = _root_.List.zip left right := by
  induction left generalizing right with
  | nil => cases right <;> rfl
  | cons _ _ ih => cases right with
    | nil => rfl
    | cons _ _ => exact congrArg (_ :: ·) (ih _)

@[simp] theorem length_eq {α : Type} (list : List α) : Foldable.length list = (list.length : Int) := by
  have from_count : ∀ (list : List α) (count : Int), Foldable.listLengthFrom list count = count + list.length := by
    intro list
    induction list with
    | nil => intro count; simp [Foldable.listLengthFrom]
    | cons _ _ ih => intro count; simp only [Foldable.listLengthFrom, ih, List.length_cons]; omega
  simpa [Foldable.length, Foldable.listLength] using from_count list 0

@[simp] theorem traverse_eq {α β : Type} (f : α → Option β) (list : List α) :
    Traversable.traverse f list = list.mapM f := by
  induction list with
  | nil => rfl
  | cons x xs ih =>
    have step : Traversable.traverse f (x :: xs) = ((f x).map (· :: ·) <*> Traversable.traverse f xs) := rfl
    rw [step, ih, List.mapM_cons]
    cases f x <;> cases xs.mapM f <;> rfl

end

variable {α β : Type} [Ord α] [Std.TransOrd α]

/-! ## Sets -/

/-- Membership as a proposition. -/
def Set.Has (set : Set α) (x : α) : Prop := set.member x = true

theorem Set.has_congr {set : Set α} (same : compare x y = .eq) : set.Has x ↔ set.Has y := by
  simp only [Set.Has, Set.member]
  rw [Std.TreeSet.contains_congr same]

omit [Std.TransOrd α] in
@[simp] theorem Set.has_empty : ¬(Set.empty : Set α).Has x := by
  simp [Set.Has, Set.member, Set.empty]

omit [Std.TransOrd α] in
@[simp] theorem Set.has_emptyCollection : ¬(∅ : Set α).Has x := Set.has_empty

@[simp] theorem Set.has_insert {set : Set α} :
    (Set.insert y set).Has x ↔ compare y x = .eq ∨ set.Has x := by
  simp [Set.Has, Set.member, Set.insert, Std.TreeSet.contains_insert]

@[simp] theorem Set.has_singleton : (Set.singleton y : Set α).Has x ↔ compare y x = .eq := by
  have := Set.has_insert (set := (∅ : Set α)) (x := x) (y := y)
  simpa [Set.insert, Set.singleton] using this

theorem Set.has_foldl_insert {elements : List α} {set : Set α} :
    (elements.foldl (fun set element => Set.insert element set) set).Has x ↔
      set.Has x ∨ ∃ y ∈ elements, compare y x = .eq := by
  induction elements generalizing set with
  | nil => simp
  | cons y ys ih => simp [ih, or_assoc, or_left_comm]

@[simp] theorem Set.has_fromList {elements : List α} :
    (Set.fromList elements).Has x ↔ ∃ y ∈ elements, compare y x = .eq := by
  simp [Set.fromList, Set.has_foldl_insert]

@[simp] theorem Set.has_append {left right : Set α} :
    (left ++ right).Has x ↔ left.Has x ∨ right.Has x := by
  change (Set.union left right).Has x ↔ _
  simp [Set.Has, Set.member, Set.union]

@[simp] theorem Set.has_difference {left right : Set α} :
    (Set.difference left right).Has x ↔ left.Has x ∧ ¬right.Has x := by
  simp only [Set.Has, Set.member, Set.difference, Std.TreeSet.contains_iff_mem, Std.TreeSet.mem_filter]
  constructor
  · rintro ⟨inside, keep⟩
    refine ⟨inside, ?_⟩
    have same : compare (left.get x inside) x = .eq := Std.TreeSet.compare_get_self inside
    simpa [Std.TreeSet.contains_congr same, ← Std.TreeSet.contains_iff_mem] using keep
  · rintro ⟨inside, outside⟩
    refine ⟨inside, ?_⟩
    have same : compare (left.get x inside) x = .eq := Std.TreeSet.compare_get_self inside
    simpa [Std.TreeSet.contains_congr same, ← Std.TreeSet.contains_iff_mem] using outside

@[simp] theorem Set.has_foldMap {γ : Type} {f : γ → Set α} {list : List γ} :
    (GHC.Internal.Foldable.foldMap f list).Has x ↔ ∃ y ∈ list, (f y).Has x := by
  rw [foldMap_eq]
  induction list with
  | nil => simp
  | cons y ys ih => simp [ih]

/-! ## Maps -/

@[simp] theorem Map.lookup_emptyCollection : (∅ : Map α β).lookup x = none := by
  simp [Map.lookup]

theorem Map.lookup_insert {map : Map α β} :
    (Map.insert y v map).lookup x = if compare y x = .eq then some v else map.lookup x := by
  simp [Map.lookup, Map.insert, Std.TreeMap.getElem?_insert]

theorem Map.lookup_delete {map : Map α β} :
    (Map.delete y map).lookup x = if compare y x = .eq then none else map.lookup x := by
  simp [Map.lookup, Map.delete, Std.TreeMap.getElem?_erase]

theorem Map.lookup_delete_all {map : Map α β} {keys : List α} :
    (GHC.Internal.Foldable.foldl' (GHC.Internal.Base.flip Map.delete) map keys).lookup x =
      if ∃ y ∈ keys, compare y x = .eq then none else map.lookup x := by
  rw [foldl'_eq]
  induction keys generalizing map with
  | nil => simp
  | cons y ys ih =>
    rw [List.foldl_cons, ih]
    simp only [GHC.Internal.Base.flip, Map.lookup_delete]
    by_cases first : compare y x = .eq <;> simp [first]

theorem Map.lookup_filterWithKey {map : Map α β} (h : (Map.filterWithKey keep map).lookup x = some v) :
    map.lookup x = some v := by
  simp only [Map.lookup, Map.filterWithKey] at h ⊢
  rw [Std.TreeMap.getElem?_filter] at h
  obtain ⟨same, _⟩ := Option.pfilter_eq_some_iff.mp h
  exact same

end Hs
