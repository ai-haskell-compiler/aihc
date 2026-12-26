import Grin.Containers.MapTree
import Grin.Containers.Set

/-!
# The meaning of the operations of `Data.Map`

The elements of a map are pairs of a key and a value. They are a sorted list, and
the order looks only at the keys. `find` gives the value of a key in this list.
Each theorem about a function that builds a map gives the list of the result.
The theorems `find_insertion`, `find_deletion`, and `find_filter` then say what
`lookup` gives.
-/

namespace Fc
open Data.Map.Internal Data.Set GHC.Types Containers

variable {k a : Type} {dOrd : GHC.Classes.«$Dict$Ord» k} {cmp : k → k → _root_.Ordering}

namespace Containers

/-- The order of the keys of two pairs. -/
def onKeys (cmp : k → k → _root_.Ordering) (p q : k × a) : _root_.Ordering := cmp p.1 q.1

instance [Std.TransCmp cmp] : Std.TransCmp (onKeys (a := a) cmp) where
  eq_swap := Std.OrientedCmp.eq_swap (cmp := cmp)
  isLE_trans := Std.TransCmp.isLE_trans (cmp := cmp)

/-- The value of a key. -/
def find (cmp : k → k → _root_.Ordering) (xs : List (k × a)) (x : k) : Option a :=
  (xs.find? fun p => cmp x p.1 == .eq).map Prod.snd

/-- Remove a key. -/
def without (cmp : k → k → _root_.Ordering) (x : k) (xs : List (k × a)) : List (k × a) :=
  xs.filter fun p => cmp x p.1 != .eq

@[simp] theorem find_nil : find cmp ([] : List (k × a)) x = none := rfl

theorem find_none {xs : List (k × a)} (h : ∀ p ∈ xs, cmp x p.1 ≠ .eq) : find cmp xs x = none := by
  simp only [find, Option.map_eq_none_iff, List.find?_eq_none, beq_iff_eq]
  exact h

theorem find_append {xs ys : List (k × a)} : find cmp (xs ++ ys) x = (find cmp xs x).or (find cmp ys x) := by
  simp only [find, List.find?_append]
  cases xs.find? _ <;> rfl

theorem find_cons {ys : List (k × a)} : find cmp ((y, v) :: ys) x = if cmp x y = .eq then some v else find cmp ys x := by
  simp only [find, List.find?_cons]
  cases cmp x y <;> rfl

/-- The value that `find` gives is in the list, with an equal key. -/
theorem find_mem {xs : List (k × a)} (h : find cmp xs x = some v) : ∃ y, (y, v) ∈ xs ∧ cmp x y = .eq := by
  simp only [find, Option.map_eq_some_iff] at h
  obtain ⟨⟨y, _⟩, found, rfl⟩ := h
  exact ⟨y, List.mem_of_find?_eq_some found, by simpa using List.find?_some found⟩

theorem find_congr [Std.TransCmp cmp] {xs : List (k × a)} (h : cmp x y = .eq) : find cmp xs x = find cmp xs y := by
  simp only [find, congr_left h]

theorem find_keep {xs : List (k × a)} {p : k × a → _root_.Bool} (h : ∀ q ∈ xs, cmp x q.1 = .eq → p q = true) :
    find cmp (xs.filter p) x = find cmp xs x := by
  induction xs with
  | nil => rfl
  | cons q xs ih =>
    have ih := ih fun q hq => h q (.tail _ hq)
    have first := h q (.head _)
    obtain ⟨y, v⟩ := q
    rw [List.filter_cons, find_cons]
    split
    · rw [find_cons, ih]
    · next drop => rw [ih, ite_eq_right fun same => drop (first same)]

theorem find_drop {xs : List (k × a)} {p : k × a → _root_.Bool} (h : ∀ q ∈ xs, cmp x q.1 = .eq → p q = false) :
    find cmp (xs.filter p) x = none := by
  refine find_none fun q hq same => ?_
  obtain ⟨hq, keep⟩ := List.mem_filter.mp hq
  rw [h q hq same] at keep; contradiction

/-- The test of a filter gets the key in the map. This key is equal to `x`, but it
can be a different value. The test must give the same answer for equal keys. -/
theorem find_filter {xs : List (k × a)} {p : k → a → _root_.Bool} (same : ∀ y z v, cmp y z = .eq → p y v = p z v) :
    Sorted (onKeys cmp) xs → [Std.TransCmp cmp] → find cmp (xs.filter fun q => p q.1 q.2) x = (find cmp xs x).filter (p x) := by
  intro sorted _
  induction xs with
  | nil => rfl
  | cons q xs ih =>
    obtain ⟨first, rest⟩ := List.pairwise_cons.mp sorted
    obtain ⟨y, v⟩ := q
    rw [List.filter_cons, find_cons]
    by_cases equal : cmp x y = .eq
    · rw [ite_eq_left equal]
      have others : ∀ q ∈ xs, cmp x q.1 ≠ .eq := fun q hq h => by
        have := first q hq
        simp only [onKeys, ← congr_left equal, h] at this
        contradiction
      simp only [Option.filter, same x y v equal]
      split
      · rw [find_cons, ite_eq_left equal]
      · exact find_none fun q hq => others q (List.mem_filter.mp hq).1
    · rw [ite_eq_right equal]
      split
      · rw [find_cons, ite_eq_right equal, ih rest]
      · exact ih rest

section
variable [Std.TransCmp cmp]

theorem find_without {xs : List (k × a)} :
    find cmp (without cmp y xs) x = if cmp x y = .eq then none else find cmp xs x := by
  split
  · next equal => exact find_drop fun q _ h => by simp [← congr_left equal, h]
  · next other =>
    refine find_keep fun q _ h => ?_
    simp only [bne_iff_ne]
    exact fun h' => other (by rw [congr_right h', h])

theorem find_insertion {xs : List (k × a)} :
    find cmp (insertion (onKeys cmp) (y, v) xs) x = if cmp x y = .eq then some v else find cmp xs x := by
  have equal : ∀ q : k × a, cmp x q.1 = .eq → cmp y q.1 = cmp y x := fun q h => (congr_right h).symm
  rw [insertion, find_append, find_cons]
  cases order : cmp x y
  · rw [below, above, find_keep, find_drop]
    · simp
    · intro q _ h; simp [onKeys, equal q h, gt_of_lt order]
    · intro q _ h; simp [onKeys, equal q h, gt_of_lt order]
  · rw [below, find_drop]
    · simp
    · intro q _ h; simp [onKeys, equal q h, eq_symm order]
  · rw [below, above, find_drop, find_keep]
    · simp
    · intro q _ h; simp [onKeys, equal q h, lt_of_gt order]
    · intro q _ h; simp [onKeys, equal q h, lt_of_gt order]
end

end Containers

/-! ## Valid maps -/

/-- The pairs from left to right. -/
def Data.Map.Internal.Map.toList (t : Map k a) : List (k × a) := t.toSet.toList
def Data.Map.Internal.Map.Valid (t : Map k a) : Prop := t.toSet.Valid
def Data.Map.Internal.Map.count (t : Map k a) : Nat := t.toSet.count

/-- The operation gives a valid map with these pairs. -/
def BuildsMap (result : Option (Map k a)) (pairs : List (k × a)) : Prop :=
  ∃ t, result = some t ∧ t.Valid ∧ t.toList = pairs

theorem of_set {result : Option (Map k a)} {set : Option (SetOf (k × a))} (h : result.map Map.toSet = set) (builds : Builds set pairs) : BuildsMap result pairs := by
  subst h
  obtain ⟨t, eq, valid, elements⟩ := builds
  cases result with
  | none => contradiction
  | some t' => cases eq; exact ⟨t', rfl, valid, elements⟩

/-- Use the result of a recursive call: name the map, and count its pairs. -/
macro "take_map " call:term " with " tree:ident valid:ident elements:ident count:ident : tactic => `(tactic| (
  refine Exists.elim $call ?_
  intro $tree:ident result
  have $valid:ident := result.2.1
  have $elements:ident := result.2.2
  have $count:ident := count_of result.2.2
  try simp only [List.length_append, List.length_cons, List.length_nil, Internal.Set.length_toList] at $count:ident
  simp only [result.1, Option.bind_some]
  clear result))

theorem Map.sorted_node [Std.TransCmp cmp] {l r : Map k a} (h : Sorted (onKeys cmp) (Map.Bin s x v l r).toList) :
    Sorted (onKeys cmp) l.toList ∧ Sorted (onKeys cmp) r.toList ∧ (∀ p ∈ l.toList, onKeys cmp (x, v) p = .gt) ∧
      (∀ p ∈ r.toList, onKeys cmp (x, v) p = .lt) :=
  Containers.sorted_node.mp h

/-! ## Questions about a map -/

theorem find_node [Std.TransCmp cmp] {ls rs : List (k × a)} (left : ∀ p ∈ ls, onKeys cmp (y, v) p = .gt)
    (right : ∀ p ∈ rs, onKeys cmp (y, v) p = .lt) : find cmp (ls ++ (y, v) :: rs) x =
      match cmp x y with
      | .lt => find cmp ls x
      | .eq => some v
      | .gt => find cmp rs x := by
  have equal : ∀ q : k × a, cmp x q.1 = .eq → cmp y q.1 = cmp y x := fun q h => (congr_right h).symm
  rw [find_append, find_cons]
  cases order : cmp x y
  · rw [find_none (xs := rs)]
    · simp
    · intro q hq h; have := right q hq; simp [onKeys, equal q h, gt_of_lt order] at this
  · rw [find_none (xs := ls)]
    · simp
    · intro q hq h; have := left q hq; simp [onKeys, equal q h, eq_symm order] at this
  · rw [find_none (xs := ls)]
    · simp
    · intro q hq h; have := left q hq; simp [onKeys, equal q h, lt_of_gt order] at this

def Containers.maybe : Option a → GHC.Prim.Base.Maybe a
  | none => .Nothing
  | some v => .Just v

theorem lookup_eq [Std.TransCmp cmp] (orders : Orders dOrd cmp) {t : Map k a} (sorted : Sorted (onKeys cmp) t.toList) :
    «lookup.go» k a dOrd x t = some (maybe (find cmp t.toList x)) := by
  induction t with
  | Tip => rw [«lookup.go».eq_def]; rfl
  | Bin s y v l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Map.sorted_node sorted
    rw [«lookup.go».eq_def, show (Map.Bin s y v l r).toList = l.toList ++ (y, v) :: r.toList from rfl, find_node left right]
    simp only [orders x y, Option.bind_some]
    cases order : cmp x y <;> simp only [ordering]
    · exact ihl sl
    · rfl
    · exact ihr sr

theorem mapMember_eq [Std.TransCmp cmp] (orders : Orders dOrd cmp) {t : Map k a} (sorted : Sorted (onKeys cmp) t.toList) :
    «member.go» k a dOrd x t = some (boolean (find cmp t.toList x).isSome) := by
  induction t with
  | Tip => rw [«member.go».eq_def]; rfl
  | Bin s y v l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Map.sorted_node sorted
    rw [«member.go».eq_def, show (Map.Bin s y v l r).toList = l.toList ++ (y, v) :: r.toList from rfl, find_node left right]
    simp only [orders x y, Option.bind_some]
    cases order : cmp x y <;> simp only [ordering]
    · exact ihl sl
    · rfl
    · exact ihr sr

theorem findWithDefault_eq [Std.TransCmp cmp] {default : a} (orders : Orders dOrd cmp) {t : Map k a} (sorted : Sorted (onKeys cmp) t.toList) :
    «findWithDefault.go» a k dOrd default x t = some ((find cmp t.toList x).getD default) := by
  induction t with
  | Tip => rw [«findWithDefault.go».eq_def]; rfl
  | Bin s y v l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Map.sorted_node sorted
    rw [«findWithDefault.go».eq_def, show (Map.Bin s y v l r).toList = l.toList ++ (y, v) :: r.toList from rfl, find_node left right]
    simp only [orders x y, Option.bind_some]
    cases order : cmp x y <;> simp only [ordering]
    · exact ihl sl
    · rfl
    · exact ihr sr

/-- `foldrWithKey` uses the pairs from right to left. -/
theorem foldrWithKey_eq {b : Type} {f : k → Option (a → Option (b → Option b))} {start : b} {t : Map k a} :
    «foldrWithKey.go» k a b f start t =
      t.toList.foldr (fun p (rest : Option b) => rest.bind fun v => (f p.1).bind fun g => (g p.2).bind fun h => h v) (some start) := by
  induction t generalizing start with
  | Tip => rw [«foldrWithKey.go».eq_def]; rfl
  | Bin s y w l r ihl ihr =>
    rw [«foldrWithKey.go».eq_def, show (Map.Bin s y w l r).toList = l.toList ++ (y, w) :: r.toList from rfl]
    simp only [List.foldr_append, List.foldr_cons, ← ihr]
    generalize (Option.bind («foldrWithKey.go» k a b f start r) fun v => (f y).bind fun g => (g w).bind fun h => h v) = middle
    cases middle with
    | none =>
      simp only [Option.bind_none]
      induction l.toList with
      | nil => rfl
      | cons x xs ih => simp [← ih]
    | some v => simp only [Option.bind_some, ihl]

theorem toAscList_eq {t : Map k a} : ∃ list, toAscList k a t = some list ∧ (items list).map pairValue = t.toList := by
  simp only [toAscList, foldrWithKey_eq, Option.bind_some]
  induction t.toList with
  | nil => exact ⟨.«[]», rfl, rfl⟩
  | cons p rest ih =>
    obtain ⟨list, eq, same⟩ := ih
    exact ⟨.«:» (.«(,)» p.1 p.2) list, by rw [List.foldr_cons, eq]; rfl, by simp [items, pairValue, same]⟩

/-! ## One key -/

section
variable [Std.TransCmp cmp]

theorem mapInsert_builds (orders : Orders dOrd cmp) {t : Map k a} (valid : t.Valid) (sorted : Sorted (onKeys cmp) t.toList)
    (small : t.count + 1 < limit) {b : Type} {unused : b} :
    BuildsMap («insert.go» b unused k a dOrd x x v t) (insertion (onKeys cmp) (x, v) t.toList) := by
  induction t with
  | Tip => rw [«insert.go».eq_def]; exact of_set rfl (singleton_builds (x, v))
  | Bin s y w l r ihl ihr =>
    have whole := valid
    obtain ⟨sl, sr, left, right⟩ := Map.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    have nl := sl.length_insertion (x, v)
    have nr := sr.length_insertion (x, v)
    simp only [Map.toList, Internal.Set.length_toList] at nl nr
    simp only [Map.count, Map.toSet, Internal.Set.count, Internal.Set.Balanced] at small balance
    rw [«insert.go».eq_def, show (Map.Bin s y w l r).toList = l.toList ++ (y, w) :: r.toList from rfl]
    simp only [orders x y, Option.bind_some]
    cases order : cmp x y <;> simp only [ordering]
    · rw [insertion_lt (x := (x, v)) left right order]
      take_map ihl hl sl (by simp only [Map.count]; omega) with u valid elements count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact of_set balanceL_toSet (balanceL_builds valid hr (by simp only [Heavy, Map.toList] at *; omega) (by simp only [Map.toList] at *; omega))
    · rw [insertion_eq (x := (x, v)) left right order]
      split
      · next same =>
        split at same
        · contradiction
        · next same' => cases same_tree same; cases same_tree same'; exact ⟨_, rfl, whole, rfl⟩
      · exact of_set rfl (bin_builds (x := (x, v)) hl hr balance size)
    · rw [insertion_gt (x := (x, v)) left right order]
      take_map ihr hr sr (by simp only [Map.count]; omega) with u valid elements count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact of_set balanceR_toSet (balanceR_builds hl valid (by simp only [Heavy, Map.toList] at *; omega) (by simp only [Map.toList] at *; omega))

theorem strictInsert_builds (orders : Orders dOrd cmp) {t : Map k a} (valid : t.Valid) (sorted : Sorted (onKeys cmp) t.toList)
    (small : t.count + 1 < limit) :
    BuildsMap (Data.Map.Strict.Internal.«insert.go» k a dOrd x v t) (insertion (onKeys cmp) (x, v) t.toList) := by
  induction t with
  | Tip => rw [Data.Map.Strict.Internal.«insert.go».eq_def]; exact of_set rfl (singleton_builds (x, v))
  | Bin s y w l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Map.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    have nl := sl.length_insertion (x, v)
    have nr := sr.length_insertion (x, v)
    simp only [Map.toList, Internal.Set.length_toList] at nl nr
    simp only [Map.count, Map.toSet, Internal.Set.count, Internal.Set.Balanced] at small balance
    rw [Data.Map.Strict.Internal.«insert.go».eq_def, show (Map.Bin s y w l r).toList = l.toList ++ (y, w) :: r.toList from rfl]
    simp only [orders x y, Option.bind_some]
    cases order : cmp x y <;> simp only [ordering]
    · rw [insertion_lt (x := (x, v)) left right order]
      take_map ihl hl sl (by simp only [Map.count]; omega) with u valid elements count
      rw [← elements]
      exact of_set balanceL_toSet (balanceL_builds valid hr (by simp only [Heavy, Map.toList] at *; omega) (by simp only [Map.toList] at *; omega))
    · rw [insertion_eq (x := (x, v)) left right order]
      exact of_set rfl (bin_builds (x := (x, v)) hl hr balance size)
    · rw [insertion_gt (x := (x, v)) left right order]
      take_map ihr hr sr (by simp only [Map.count]; omega) with u valid elements count
      rw [← elements]
      exact of_set balanceR_toSet (balanceR_builds hl valid (by simp only [Heavy, Map.toList] at *; omega) (by simp only [Map.toList] at *; omega))

theorem mapDelete_builds (orders : Orders dOrd cmp) {t : Map k a} (valid : t.Valid) (sorted : Sorted (onKeys cmp) t.toList)
    (small : t.count < limit) : BuildsMap («delete.go» k a dOrd x t) (without cmp x t.toList) := by
  induction t with
  | Tip => rw [«delete.go».eq_def]; exact ⟨_, rfl, trivial, rfl⟩
  | Bin s y w l r ihl ihr =>
    have whole := valid
    obtain ⟨sl, sr, left, right⟩ := Map.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    have nl := sl.length_deletion (x, w)
    have nr := sr.length_deletion (x, w)
    simp only [Map.toList, Internal.Set.length_toList] at nl nr
    simp only [Map.count, Map.toSet, Internal.Set.count, Internal.Set.Balanced] at small balance
    rw [«delete.go».eq_def]
    show BuildsMap _ (deletion (onKeys cmp) (x, w) (l.toList ++ (y, w) :: r.toList))
    simp only [orders x y, Option.bind_some]
    cases order : cmp x y <;> simp only [ordering]
    · rw [deletion_lt (x := (x, w)) left right order]
      take_map ihl hl sl (by simp only [Map.count]; omega) with u valid elements count
      change u.toList = deletion (onKeys cmp) (x, w) l.toList at elements
      change u.toSet.count = (deletion (onKeys cmp) (x, w) l.toList).length at count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact of_set balanceR_toSet (balanceR_builds valid hr (by simp only [Heavy, Map.toList] at *; omega) (by simp only [Map.toList] at *; omega))
    · rw [deletion_eq (x := (x, w)) left right order]
      exact of_set glue_toSet (glue_builds hl hr balance (by omega))
    · rw [deletion_gt (x := (x, w)) left right order]
      take_map ihr hr sr (by simp only [Map.count]; omega) with u valid elements count
      change u.toList = deletion (onKeys cmp) (x, w) r.toList at elements
      change u.toSet.count = (deletion (onKeys cmp) (x, w) r.toList).length at count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact of_set balanceL_toSet (balanceL_builds hl valid (by simp only [Heavy, Map.toList] at *; omega) (by simp only [Map.toList] at *; omega))
end

/-! ## All pairs -/

/-- `filterWithKey` needs a test that has an answer for each pair of the map. It
does not need an order. -/
theorem filterWithKey_builds {f : k → Option (a → Option GHC.Types.Bool)} {keep : k → a → _root_.Bool} {t : Map k a}
    (test : ∀ p ∈ t.toList, (f p.1).bind (fun g => g p.2) = some (boolean (keep p.1 p.2))) (valid : t.Valid) (small : t.count < limit) :
    BuildsMap (filterWithKey k a f t) (t.toList.filter fun p => keep p.1 p.2) := by
  induction t with
  | Tip => rw [filterWithKey.eq_def]; exact ⟨_, rfl, trivial, rfl⟩
  | Bin s y w l r ihl ihr =>
    have whole := valid
    obtain ⟨size, balance, hl, hr⟩ := valid
    simp only [Map.count, Map.toSet, Internal.Set.count] at small
    rw [show (Map.Bin s y w l r).toList = l.toList ++ (y, w) :: r.toList from rfl] at test ⊢
    have le1 := List.length_filter_le (fun p => keep p.1 p.2) l.toList
    have le2 := List.length_filter_le (fun p => keep p.1 p.2) r.toList
    simp only [Map.toList, Internal.Set.length_toList] at le1 le2
    rw [filterWithKey.eq_def]
    dsimp only
    take_map ihr (fun p hp => test p (by simp [hp])) hr (by simp only [Map.count]; omega) with v valid2 elements2 count2
    take_map ihl (fun p hp => test p (by simp [hp])) hl (by simp only [Map.count]; omega) with u valid1 elements1 count1
    simp only [test (y, w) (by simp), Option.bind_some, List.filter_append, List.filter_cons, ← elements1, ← elements2]
    simp only [Map.toList] at *
    cases keep y w <;> simp only [boolean, _root_.Bool.false_eq_true, ite_true, ite_false]
    · exact of_set link2_toSet (link2_builds valid1 valid2 (by omega))
    · split
      · next same =>
        split at same
        · contradiction
        · next same' => cases same_tree same; cases same_tree same'; exact ⟨_, rfl, whole, rfl⟩
      · exact of_set link_toSet (link_builds valid1 valid2 (by omega))

/-! ## From a list -/

/-- The pairs of the state of `fromList`. -/
def mapBuilderList : MapBuilder k a → List (k × a)
  | .BAsc stack => stack.toSet.toList
  | .BMap t => t.toList

/-- A correct state of `fromList`, with space for `more` pairs. -/
def MapBuilderValid (cmp : k → k → _root_.Ordering) (more : Nat) (builder : MapBuilder k a) : Prop :=
  Sorted (onKeys cmp) (mapBuilderList builder) ∧ (mapBuilderList builder).length + more + 1 < limit ∧
    match builder with
    | .BAsc stack => stack.toSet.Rising 0
    | .BMap t => t.Valid

variable [Std.TransCmp cmp]

theorem mapInsertB_builds (orders : Orders dOrd cmp) {builder : MapBuilder k a} (valid : MapBuilderValid cmp (more + 1) builder) :
    ∃ builder', insertB k a dOrd x v builder = some builder' ∧ MapBuilderValid cmp more builder' ∧
      mapBuilderList builder' = insertion (onKeys cmp) (x, v) (mapBuilderList builder) := by
  obtain ⟨sorted, small, shape⟩ := valid
  have length := (sorted.length_insertion (x, v)).2
  suffices ∃ builder', insertB k a dOrd x v builder = some builder' ∧
      mapBuilderList builder' = insertion (onKeys cmp) (x, v) (mapBuilderList builder) ∧
      match builder' with
      | .BAsc stack => stack.toSet.Rising 0
      | .BMap t => t.Valid by
    obtain ⟨builder', eq, elements, shape'⟩ := this
    exact ⟨builder', eq, ⟨by rw [elements]; exact sorted.insertion, by rw [elements]; omega, shape'⟩, elements⟩
  cases builder with
  | BMap t =>
    simp only [insertB, mapBuilderList] at *
    take_map mapInsert_builds (x := x) (v := v) (unused := x) orders shape sorted
      (by simp only [Map.count, ← Internal.Set.length_toList, Map.toList] at *; omega) with u valid elements count
    exact ⟨_, rfl, elements, valid⟩
  | BAsc stack =>
    cases stack with
    | Nada => exact ⟨_, rfl, rfl, trivial, ⟨0, rfl⟩, Nat.zero_le _, trivial⟩
    | Push y w l rest =>
      have rising := shape
      obtain ⟨validL, completeL, _, higher⟩ := shape
      have split : (Stack.Push y w l rest).toSet.toList = (rest.toSet.toList ++ l.toSet.toList) ++ (y, w) :: [] := by
        simp [Stack.toSet, Internal.Stack.toList]
      simp only [mapBuilderList] at sorted small ⊢
      rw [split] at sorted ⊢
      obtain ⟨_, _, left, right⟩ := Containers.sorted_node.mp sorted
      simp only [insertB, orders x y, Option.bind_some]
      cases order : cmp x y <;> simp only [ordering]
      · take_map of_set ascLinkAll_toSet (ascLinkAll_builds rising (by omega)) with t valid elements count
        take_map mapInsert_builds (x := x) (v := v) (unused := x) orders valid (by rw [elements, split]; exact sorted)
          (by simp only [Map.count, count]; omega) with u valid' elements' count'
        exact ⟨_, rfl, by rw [← split, ← elements]; exact elements', valid'⟩
      · exact ⟨_, rfl, by
          rw [insertion_eq (x := (x, v)) left right order]
          simp [«$WPush», «$WBAsc», Stack.toSet, Internal.Stack.toList], validL, completeL, Nat.zero_le _, higher⟩
      · rw [insertion_gt (x := (x, v)) left right order]
        cases l with
        | Tip =>
          have := ascLinkTop_builds (t := .Bin (int 1) (y, w) .Tip .Tip) (x := (x, v)) (stack := rest.toSet)
            ⟨rfl, .inl (by simp [Internal.Set.count]), trivial, trivial⟩ ⟨1, rfl⟩ (by simp [Internal.Set.count]) higher
            (by simp only [split, List.length_append, List.length_singleton, Internal.Set.count] at *; omega)
          obtain ⟨s, eq, rising', elements⟩ := this
          rw [show (Internal.Set.Bin (int 1) (y, w) (.Tip : SetOf (k × a)) .Tip).count = 1 from rfl,
            show (Internal.Set.Bin (int 1) (y, w) (.Tip : SetOf (k × a)) .Tip) = (singleton k a y w).toSet from rfl,
            ← ascLinkTop_toSet, Option.map_eq_some_iff] at eq
          obtain ⟨s', eq, rfl⟩ := eq
          refine ⟨.BAsc s', ?_, ?_, rising'⟩
          · show Option.bind (ascLinkTop k a rest (.«I#» (int 1)) (singleton k a y w) x v) _ = _
            rw [eq]; rfl
          · simpa [mapBuilderList, Map.toSet, Internal.Set.toList] using elements
        | Bin s z _ ll lr =>
          exact ⟨_, rfl, by simp [«$WPush», «$WBAsc», Stack.toSet, Internal.Stack.toList, Map.toSet, Internal.Set.toList],
            trivial, ⟨0, rfl⟩, Nat.zero_le _, validL, completeL, by simp [Map.toSet, Internal.Set.count], higher⟩

/-- `fromList` puts the pairs in the map from the first to the last. -/
theorem mapFromList_builds (orders : Orders dOrd cmp) {list : GHC.Types.«[]» (GHC.Tuple.Tuple2 k a)}
    (small : (items list).length + 1 < limit) :
    BuildsMap (Data.Map.Strict.Internal.fromList k a dOrd list)
      (((items list).map pairValue).foldl (fun xs p => insertion (onKeys cmp) p xs) []) := by
  rw [List.foldl_map]
  obtain ⟨last, eq, ⟨_, small', shape⟩, elements⟩ := fold_builds (view := mapBuilderList) (Keep := MapBuilderValid cmp)
    (f := fun state => some fun p => match p with | .«(,)» x v => insertB k a dOrd x v state)
    (step := fun xs p => insertion (onKeys cmp) (pairValue p) xs)
    (fun n state x keep => by cases x; exact mapInsertB_builds orders keep) list
    (.BAsc .Nada) ⟨sorted_nil, by simp only [mapBuilderList, Stack.toSet, Internal.Stack.toList, List.length_nil]; omega, trivial⟩
  simp only [Data.Map.Strict.Internal.fromList, «$WBAsc», GHC.Internal.Foldable.listFoldl', eq, Option.bind_some]
  cases last with
  | BMap t => exact ⟨t, rfl, shape, elements⟩
  | BAsc stack =>
    have := of_set ascLinkAll_toSet (ascLinkAll_builds shape (by simp only [mapBuilderList] at small'; omega))
    rwa [show stack.toSet.toList = _ from elements] at this

end Fc
