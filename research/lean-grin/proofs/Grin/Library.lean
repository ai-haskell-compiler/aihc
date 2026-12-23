import Hs

/-!
# Facts about the library functions

The generated code uses sets and maps. These lemmas say which elements a set
has and what a map gives for a key. They need an order that is transitive.
Two keys are the same key when `compare` gives `.eq`.
-/

namespace Hs

variable {α β : Type} [Ord α] [Std.TransOrd α]

/-! ## Sets -/

/-- Membership as a proposition. -/
def Set.Has (set : Set α) (x : α) : Prop := set.member x = true

omit [Std.TransOrd α] in
theorem Set.member_eq_false {set : Set α} : set.member x = false ↔ ¬set.Has x := by
  simp [Set.Has]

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
    (foldMap f list).Has x ↔ ∃ y ∈ list, (f y).Has x := by
  induction list with
  | nil => simp [foldMap]
  | cons y ys ih =>
    have : foldMap f (y :: ys) = f y ++ foldMap f ys := rfl
    simp [this, ih]

/-! ## Maps -/

@[simp] theorem Map.lookup_empty : (Map.empty : Map α β).lookup x = none := by
  simp [Map.lookup, Map.empty]

@[simp] theorem Map.lookup_emptyCollection : (∅ : Map α β).lookup x = none := Map.lookup_empty

theorem Map.lookup_congr {map : Map α β} (same : compare x y = .eq) :
    map.lookup x = map.lookup y := by
  simp only [Map.lookup]
  exact Std.TreeMap.getElem?_congr same

theorem Map.lookup_insert {map : Map α β} :
    (Map.insert y v map).lookup x = if compare y x = .eq then some v else map.lookup x := by
  simp [Map.lookup, Map.insert, Std.TreeMap.getElem?_insert]

theorem Map.lookup_delete {map : Map α β} :
    (Map.delete y map).lookup x = if compare y x = .eq then none else map.lookup x := by
  simp [Map.lookup, Map.delete, Std.TreeMap.getElem?_erase]

theorem Map.lookup_delete_all {map : Map α β} {keys : List α} :
    (foldl' (flip Map.delete) map keys).lookup x =
      if ∃ y ∈ keys, compare y x = .eq then none else map.lookup x := by
  induction keys generalizing map with
  | nil => simp [foldl']
  | cons y ys ih =>
    have : foldl' (flip Map.delete) map (y :: ys) = foldl' (flip Map.delete) (Map.delete y map) ys := rfl
    rw [this, ih, Map.lookup_delete]
    by_cases first : compare y x = .eq <;> simp [first]

theorem Map.lookup_filterWithKey {map : Map α β} (h : (Map.filterWithKey keep map).lookup x = some v) :
    map.lookup x = some v := by
  simp only [Map.lookup, Map.filterWithKey] at h ⊢
  rw [Std.TreeMap.getElem?_filter] at h
  obtain ⟨same, _⟩ := Option.pfilter_eq_some_iff.mp h
  exact same

end Hs
