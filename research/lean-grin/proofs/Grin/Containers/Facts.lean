import Grin.Containers.Map

/-!
# The facts about sets and maps for the proofs about the passes

`GoodSet` and `GoodMap` are the invariants of the trees that the program builds.
Each operation has a result, it keeps the invariant, and the theorem says what a
later question gives. A proof about a pass needs only the theorems of this file.

Two keys are the same key when `cmp` gives `.eq`. For the variables of GRIN,
`cmp` is `varOrder`, and `grinVar_orders` is the condition `Orders`.
-/

namespace Fc
open GHC.Types Containers

variable {k a : Type} {dOrd : GHC.Classes.«$Dict$Ord» k} {cmp : k → k → _root_.Ordering}

/-- A correct set: the tree is valid, and its elements are sorted. -/
structure GoodSet (cmp : k → k → _root_.Ordering) (t : SetOf k) : Prop where
  valid : t.Valid
  sorted : Sorted cmp t.toList

/-- A correct map: the tree is valid, and its keys are sorted. -/
structure GoodMap (cmp : k → k → _root_.Ordering) (t : Data.Map.Internal.Map k a) : Prop where
  valid : t.Valid
  sorted : Sorted (onKeys cmp) t.toList

/-- The set has an element that is equal to `x`. -/
def Data.Set.Internal.Set.Has (cmp : k → k → _root_.Ordering) (t : SetOf k) (x : k) : _root_.Bool := has cmp t.toList x

/-- The value of a key of the map. -/
def Data.Map.Internal.Map.get (cmp : k → k → _root_.Ordering) (t : Data.Map.Internal.Map k a) (x : k) : Option a :=
  find cmp t.toList x

theorem GoodSet.empty : GoodSet cmp .Tip := ⟨trivial, sorted_nil⟩
theorem GoodMap.empty : GoodMap (a := a) cmp .Tip := ⟨trivial, sorted_nil⟩
theorem Set.has_empty : Data.Set.Internal.Set.Has cmp .Tip x = false := rfl
theorem Map.get_empty : (Data.Map.Internal.Map.Tip : Data.Map.Internal.Map k a).get cmp x = none := rfl

variable [Std.TransCmp cmp]

/-! ## Sets -/

section
open Data.Set.Internal
variable {s t : SetOf k}

theorem GoodSet.member (good : GoodSet cmp t) (orders : Orders dOrd cmp) :
    «member.go» k dOrd x t = some (boolean (t.Has cmp x)) := member_eq orders good.sorted

theorem GoodSet.insert (good : GoodSet cmp t) (orders : Orders dOrd cmp) (small : t.count + 1 < limit) :
    ∃ u, Data.Set.Internal.insert k dOrd x t = some u ∧ GoodSet cmp u ∧ u.count ≤ t.count + 1 ∧
      ∀ y, u.Has cmp y = (cmp x y == .eq || t.Has cmp y) := by
  obtain ⟨u, eq, valid, elements⟩ := insert_builds (x := x) (unused := x) orders good.valid good.sorted small
  refine ⟨u, eq, ⟨valid, elements ▸ good.sorted.insertion⟩, ?_, fun y => ?_⟩
  · rw [count_of elements, ← Set.length_toList]; exact (good.sorted.length_insertion x).2
  · rw [Set.Has, elements, has_insertion]; rfl

theorem GoodSet.delete (good : GoodSet cmp t) (orders : Orders dOrd cmp) (small : t.count < limit) :
    ∃ u, «delete.go» k dOrd x t = some u ∧ GoodSet cmp u ∧ u.count ≤ t.count ∧
      ∀ y, u.Has cmp y = (cmp x y != .eq && t.Has cmp y) := by
  obtain ⟨u, eq, valid, elements⟩ := delete_builds (x := x) orders good.valid good.sorted small
  refine ⟨u, eq, ⟨valid, elements ▸ good.sorted.deletion⟩, ?_, fun y => ?_⟩
  · rw [count_of elements, ← Set.length_toList]; exact (good.sorted.length_deletion x).1
  · rw [Set.Has, elements, has_deletion]; rfl

theorem GoodSet.union (left : GoodSet cmp s) (right : GoodSet cmp t) (orders : Orders dOrd cmp) (small : s.count + t.count + 1 < limit) :
    ∃ u, Data.Set.Internal.union k dOrd s t = some u ∧ GoodSet cmp u ∧ u.count ≤ s.count + t.count ∧
      ∀ y, u.Has cmp y = (s.Has cmp y || t.Has cmp y) := by
  obtain ⟨u, eq, valid, elements, count⟩ := union_builds orders left.valid left.sorted right.valid right.sorted small
  exact ⟨u, eq, ⟨valid, elements.1⟩, count, fun y => elements.has⟩

omit [Std.TransCmp cmp] in
/-- A set that has a part of the elements of another set. -/
theorem GoodSet.of_filter [Std.TransCmp cmp] (good : GoodSet cmp s) {result : Option (SetOf k)} {p : k → _root_.Bool}
    (same : ∀ y z, cmp y z = .eq → p y = p z) (builds : Builds result (s.toList.filter p)) :
    ∃ u, result = some u ∧ GoodSet cmp u ∧ u.count ≤ s.count ∧ ∀ y, u.Has cmp y = (p y && s.Has cmp y) := by
  obtain ⟨u, eq, valid, elements⟩ := builds
  refine ⟨u, eq, ⟨valid, elements ▸ good.sorted.filter⟩, ?_, fun y => ?_⟩
  · rw [count_of elements, ← Set.length_toList]; exact List.length_filter_le ..
  · rw [Set.Has, elements, has_filter same]; rfl

theorem GoodSet.intersection (left : GoodSet cmp s) (right : GoodSet cmp t) (orders : Orders dOrd cmp)
    (smallS : s.count + 1 < limit) (small : t.count + 1 < limit) :
    ∃ u, Data.Set.Internal.intersection k dOrd s t = some u ∧ GoodSet cmp u ∧ u.count ≤ s.count ∧
      ∀ y, u.Has cmp y = (t.Has cmp y && s.Has cmp y) :=
  left.of_filter (fun _ _ => has_congr) (intersection_builds orders left.valid left.sorted right.valid right.sorted smallS small)

theorem GoodSet.difference (left : GoodSet cmp s) (right : GoodSet cmp t) (orders : Orders dOrd cmp) (small : s.count + 1 < limit) :
    ∃ u, Data.Set.Internal.difference k dOrd s t = some u ∧ GoodSet cmp u ∧ u.count ≤ s.count ∧
      ∀ y, u.Has cmp y = (!t.Has cmp y && s.Has cmp y) :=
  left.of_filter (fun _ _ h => congrArg _ (has_congr h)) (difference_builds orders left.valid left.sorted right.sorted small)

theorem GoodSet.disjoint (left : GoodSet cmp s) (right : GoodSet cmp t) (orders : Orders dOrd cmp)
    (smallS : s.count < limit) (small : t.count + 1 < limit) :
    ∃ answer, Data.Set.Internal.disjoint k dOrd s t = some (boolean answer) ∧
      (answer = true ↔ ∀ y, ¬(s.Has cmp y = true ∧ t.Has cmp y = true)) := by
  refine ⟨_, disjoint_eq orders left.valid left.sorted right.valid right.sorted smallS small, ?_⟩
  simp only [List.all_eq_true, Bool.not_eq_true', Set.Has]
  constructor
  · rintro none y ⟨first, second⟩
    obtain ⟨z, hz, same⟩ := has_iff.mp first
    rw [has_congr same, none z hz] at second
    contradiction
  · intro none z hz
    have := none z
    simp only [has_iff.mpr ⟨z, hz, self⟩, true_and] at this
    simpa using this

theorem GoodSet.fromList (orders : Orders dOrd cmp) {list : GHC.Types.«[]» k} (small : (items list).length + 1 < limit) :
    ∃ u, Data.Set.Internal.fromList k dOrd list = some u ∧ GoodSet cmp u ∧ u.count ≤ (items list).length ∧
      ∀ y, u.Has cmp y = has cmp (items list) y := by
  obtain ⟨u, eq, valid, elements⟩ := fromList_builds orders small
  have facts := Sorted.insertions (cmp := cmp) (ys := items list) sorted_nil
  refine ⟨u, eq, ⟨valid, elements ▸ facts.1⟩, ?_, fun y => ?_⟩
  · rw [count_of elements]; simpa using facts.2
  · rw [Set.Has, elements, has_insertions]; simp
end

/-! ## Maps -/

section
open Data.Map.Internal
variable {t : Data.Map.Internal.Map k a}

theorem GoodMap.lookup (good : GoodMap cmp t) (orders : Orders dOrd cmp) :
    «lookup.go» k a dOrd x t = some (maybe (t.get cmp x)) := lookup_eq orders good.sorted

theorem GoodMap.member (good : GoodMap cmp t) (orders : Orders dOrd cmp) :
    «member.go» k a dOrd x t = some (boolean (t.get cmp x).isSome) := mapMember_eq orders good.sorted

theorem GoodMap.findWithDefault (good : GoodMap cmp t) (orders : Orders dOrd cmp) {default : a} :
    «findWithDefault.go» a k dOrd default x t = some ((t.get cmp x).getD default) := findWithDefault_eq orders good.sorted

theorem GoodMap.of_insertion (good : GoodMap cmp t) {result : Option (Data.Map.Internal.Map k a)}
    (builds : BuildsMap result (insertion (onKeys cmp) (x, v) t.toList)) :
    ∃ u, result = some u ∧ GoodMap cmp u ∧ u.count ≤ t.count + 1 ∧
      ∀ y, u.get cmp y = if cmp y x = .eq then some v else t.get cmp y := by
  obtain ⟨u, eq, valid, elements⟩ := builds
  refine ⟨u, eq, ⟨valid, elements ▸ good.sorted.insertion⟩, ?_, fun y => ?_⟩
  · have := (good.sorted.length_insertion (x, v)).2
    rw [← elements] at this
    simpa only [Data.Map.Internal.Map.toList, Data.Map.Internal.Map.count, Data.Set.Internal.Set.length_toList] using this
  · rw [Data.Map.Internal.Map.get, elements, find_insertion]; rfl

/-- `insert` of `Data.Map.Lazy`. -/
theorem GoodMap.insert (good : GoodMap cmp t) (orders : Orders dOrd cmp) (small : t.count + 1 < limit) {b : Type} {unused : b} :
    ∃ u, «insert.go» b unused k a dOrd x x v t = some u ∧ GoodMap cmp u ∧ u.count ≤ t.count + 1 ∧
      ∀ y, u.get cmp y = if cmp y x = .eq then some v else t.get cmp y :=
  good.of_insertion (mapInsert_builds orders good.valid good.sorted small)

/-- `insert` of `Data.Map.Strict`. -/
theorem GoodMap.strictInsert (good : GoodMap cmp t) (orders : Orders dOrd cmp) (small : t.count + 1 < limit) :
    ∃ u, Data.Map.Strict.Internal.«insert.go» k a dOrd x v t = some u ∧ GoodMap cmp u ∧ u.count ≤ t.count + 1 ∧
      ∀ y, u.get cmp y = if cmp y x = .eq then some v else t.get cmp y :=
  good.of_insertion (strictInsert_builds orders good.valid good.sorted small)

omit [Std.TransCmp cmp] in
theorem GoodMap.of_filter [Std.TransCmp cmp] (good : GoodMap cmp t) {result : Option (Data.Map.Internal.Map k a)}
    {p : k × a → _root_.Bool} (builds : BuildsMap result (t.toList.filter p)) :
    ∃ u, result = some u ∧ GoodMap cmp u ∧ u.count ≤ t.count ∧ u.toList = t.toList.filter p := by
  obtain ⟨u, eq, valid, elements⟩ := builds
  refine ⟨u, eq, ⟨valid, elements ▸ good.sorted.filter⟩, ?_, elements⟩
  have := List.length_filter_le p t.toList
  rw [← elements] at this
  simpa only [Data.Map.Internal.Map.toList, Data.Map.Internal.Map.count, Data.Set.Internal.Set.length_toList] using this

theorem GoodMap.delete (good : GoodMap cmp t) (orders : Orders dOrd cmp) (small : t.count < limit) :
    ∃ u, «delete.go» k a dOrd x t = some u ∧ GoodMap cmp u ∧ u.count ≤ t.count ∧
      ∀ y, u.get cmp y = if cmp y x = .eq then none else t.get cmp y := by
  obtain ⟨u, eq, good', count, elements⟩ := good.of_filter (mapDelete_builds (x := x) orders good.valid good.sorted small)
  exact ⟨u, eq, good', count, fun y => by rw [Data.Map.Internal.Map.get, elements]; exact find_without⟩

/-- The test of `filterWithKey` must have an answer for each pair of the map, and
the same answer for equal keys. -/
theorem GoodMap.filterWithKey (good : GoodMap cmp t) {f : k → Option (a → Option GHC.Types.Bool)} {keep : k → a → _root_.Bool}
    (test : ∀ p ∈ t.toList, (f p.1).bind (fun g => g p.2) = some (boolean (keep p.1 p.2)))
    (same : ∀ y z v, cmp y z = .eq → keep y v = keep z v) (small : t.count < limit) :
    ∃ u, Data.Map.Internal.filterWithKey k a f t = some u ∧ GoodMap cmp u ∧ u.count ≤ t.count ∧
      ∀ y, u.get cmp y = (t.get cmp y).filter (keep y) := by
  obtain ⟨u, eq, good', count, elements⟩ := good.of_filter (filterWithKey_builds test good.valid small)
  exact ⟨u, eq, good', count, fun y => by rw [Data.Map.Internal.Map.get, elements]; exact find_filter same good.sorted⟩

theorem find_insertions {ys xs : List (k × a)} : find cmp (ys.foldl (fun xs p => insertion (onKeys cmp) p xs) xs) x =
    (find cmp ys.reverse x).or (find cmp xs x) := by
  induction ys generalizing xs with
  | nil => rfl
  | cons p ys ih =>
    obtain ⟨y, v⟩ := p
    rw [List.foldl_cons, ih, find_insertion, List.reverse_cons, find_append, find_cons]
    cases find cmp ys.reverse x <;> by_cases h : cmp x y = .eq <;> simp [h]

/-- When a key is in the list two times, the last value is the value of the key. -/
theorem GoodMap.fromList (orders : Orders dOrd cmp) {list : GHC.Types.«[]» (GHC.Tuple.Tuple2 k a)}
    (small : (items list).length + 1 < limit) :
    ∃ u, Data.Map.Strict.Internal.fromList k a dOrd list = some u ∧ GoodMap cmp u ∧ u.count ≤ (items list).length ∧
      ∀ y, u.get cmp y = find cmp ((items list).map pairValue).reverse y := by
  obtain ⟨u, eq, valid, elements⟩ := mapFromList_builds orders small
  have facts := Sorted.insertions (cmp := onKeys cmp) (ys := (items list).map pairValue) sorted_nil
  refine ⟨u, eq, ⟨valid, elements ▸ facts.1⟩, ?_, fun y => ?_⟩
  · have := facts.2
    rw [← elements] at this
    simpa only [Data.Map.Internal.Map.toList, Data.Map.Internal.Map.count, Data.Set.Internal.Set.length_toList, List.length_nil, List.length_map, Nat.zero_add] using this
  · rw [Data.Map.Internal.Map.get, elements, find_insertions]; simp
end

/-! ## An example: variables of GRIN -/

/-- `lookup` after `insert`, for the maps of the simplifier. -/
theorem lookup_insert {t : Data.Map.Internal.Map Aihc.Grin.Syntax.GrinVar a} (good : GoodMap varOrder t) (small : t.count + 1 < limit) :
    ((Data.Map.Strict.Internal.«insert.go» _ a Aihc.Grin.Syntax.«$fOrdGrinVar» x v t).bind fun u =>
        Data.Map.Internal.«lookup.go» _ a Aihc.Grin.Syntax.«$fOrdGrinVar» y u) =
      if varOrder y x = .eq then some (.Just v) else Data.Map.Internal.«lookup.go» _ a Aihc.Grin.Syntax.«$fOrdGrinVar» y t := by
  obtain ⟨u, eq, good', _, get⟩ := good.strictInsert (x := x) (v := v) grinVar_orders small
  rw [eq, Option.bind_some, good'.lookup grinVar_orders, good.lookup grinVar_orders, get]
  split <;> rfl

end Fc
