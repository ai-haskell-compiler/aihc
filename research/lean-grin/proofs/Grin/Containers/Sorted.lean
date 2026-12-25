import Std.Data.TreeMap.Lemmas

/-!
# Sorted lists

The elements of a search tree, from left to right, are a sorted list. This file
has the meaning of the operations on sets and maps as functions on sorted lists.
It does not use generated code. `cmp` can be the order of the elements, or for a
map the order of the keys.
-/

namespace Fc.Containers
variable {a : Type} (cmp : a → a → Ordering)

/-- Each element is smaller than all later elements. -/
def Sorted (xs : List a) : Prop := xs.Pairwise fun x y => cmp x y = .lt

/-- The elements that are smaller than `x`. -/
def below (x : a) (xs : List a) : List a := xs.filter fun y => cmp x y == .gt
/-- The elements that are larger than `x`. -/
def above (x : a) (xs : List a) : List a := xs.filter fun y => cmp x y == .lt
/-- Put `x` at its place. It replaces an equal element. -/
def insertion (x : a) (xs : List a) : List a := below cmp x xs ++ x :: above cmp x xs
/-- Remove the element that is equal to `x`. -/
def deletion (x : a) (xs : List a) : List a := xs.filter fun y => cmp x y != .eq
/-- The list has an element that is equal to `x`. -/
def has (xs : List a) (x : a) : Bool := xs.any fun y => cmp x y == .eq

variable {cmp}

theorem has_iff : has cmp xs x = true ↔ ∃ y ∈ xs, cmp x y = .eq := by simp [has]
theorem has_iff_false : has cmp xs x = false ↔ ∀ y ∈ xs, cmp x y ≠ .eq := by simp [has]

@[simp] theorem below_nil : below cmp x [] = [] := rfl
@[simp] theorem above_nil : above cmp x [] = [] := rfl
@[simp] theorem deletion_nil : deletion cmp x [] = [] := rfl
@[simp] theorem has_nil : has cmp [] x = false := rfl
@[simp] theorem insertion_nil : insertion cmp x [] = [x] := rfl
theorem has_append : has cmp (xs ++ ys) x = (has cmp xs x || has cmp ys x) := by simp [has]
theorem has_cons : has cmp (y :: ys) x = (cmp x y == .eq || has cmp ys x) := by simp [has]

theorem mem_below : y ∈ below cmp x xs ↔ y ∈ xs ∧ cmp x y = .gt := by simp [below]
theorem mem_above : y ∈ above cmp x xs ↔ y ∈ xs ∧ cmp x y = .lt := by simp [above]
theorem mem_deletion : y ∈ deletion cmp x xs ↔ y ∈ xs ∧ cmp x y ≠ .eq := by simp [deletion]
theorem mem_insertion : y ∈ insertion cmp x xs ↔ y = x ∨ y ∈ xs ∧ cmp x y ≠ .eq := by
  simp only [insertion, List.mem_append, List.mem_cons, mem_below, mem_above]
  cases h : cmp x y <;> simp [or_comm]

theorem sorted_nil : Sorted cmp [] := .nil
theorem sorted_single : Sorted cmp [x] := by simp [Sorted]

/-! ## Each node of a tree divides the elements -/

variable [Std.TransCmp cmp]

theorem gt_of_lt (h : cmp x y = .lt) : cmp y x = .gt := Std.OrientedCmp.gt_of_lt h
theorem lt_of_gt (h : cmp x y = .gt) : cmp y x = .lt := Std.OrientedCmp.lt_of_gt h
theorem eq_symm (h : cmp x y = .eq) : cmp y x = .eq := Std.OrientedCmp.eq_symm h
theorem self : cmp x x = .eq := Std.ReflCmp.compare_self
theorem lt_trans (h : cmp x y = .lt) (h' : cmp y z = .lt) : cmp x z = .lt := Std.TransCmp.lt_trans h h'
theorem congr_left (h : cmp x y = .eq) : cmp x z = cmp y z := Std.TransCmp.congr_left h
theorem congr_right (h : cmp y z = .eq) : cmp x y = cmp x z := Std.TransCmp.congr_right h

theorem sorted_node : Sorted cmp (ls ++ y :: rs) ↔
    Sorted cmp ls ∧ Sorted cmp rs ∧ (∀ l ∈ ls, cmp y l = .gt) ∧ (∀ r ∈ rs, cmp y r = .lt) := by
  simp only [Sorted, List.pairwise_append, List.pairwise_cons, List.mem_cons]
  constructor
  · rintro ⟨left, ⟨larger, right⟩, all⟩
    exact ⟨left, right, fun l h => gt_of_lt (all l h y (.inl rfl)), larger⟩
  · rintro ⟨left, right, smaller, larger⟩
    refine ⟨left, ⟨larger, right⟩, ?_⟩
    rintro l hl r (rfl | hr)
    · exact lt_of_gt (smaller l hl)
    · exact lt_trans (lt_of_gt (smaller l hl)) (larger r hr)

theorem sorted_join (hl : Sorted cmp ls) (hr : Sorted cmp rs) (left : ∀ l ∈ ls, cmp x l = .gt)
    (right : ∀ r ∈ rs, cmp x r = .lt) : Sorted cmp (ls ++ rs) :=
  List.pairwise_append.mpr ⟨hl, hr, fun l h r h' => lt_trans (lt_of_gt (left l h)) (right r h')⟩

omit [Std.TransCmp cmp] in
theorem Sorted.sublist (h : Sorted cmp ys) (sub : List.Sublist xs ys) : Sorted cmp xs := List.Pairwise.sublist sub h

omit [Std.TransCmp cmp] in
theorem Sorted.filter {p : a → Bool} (h : Sorted cmp xs) : Sorted cmp (xs.filter p) := h.sublist List.filter_sublist

theorem Sorted.insertion (h : Sorted cmp xs) : Sorted cmp (insertion cmp x xs) :=
  sorted_node.mpr ⟨h.filter, h.filter, fun _ m => (mem_below.mp m).2, fun _ m => (mem_above.mp m).2⟩

omit [Std.TransCmp cmp] in
theorem Sorted.deletion (h : Sorted cmp xs) : Sorted cmp (deletion cmp x xs) := h.filter

/-- The two sides of an element, and the element. -/
theorem Sorted.divide (h : Sorted cmp xs) (x : a) :
    xs = below cmp x xs ++ (xs.filter fun y => cmp x y == .eq) ++ above cmp x xs := by
  induction xs with
  | nil => rfl
  | cons y ys ih =>
    obtain ⟨first, rest⟩ := List.pairwise_cons.mp h
    have ih := ih rest
    simp only [below, above, List.filter_cons] at ih ⊢
    cases order : cmp x y with
    | gt => simpa using ih
    | eq =>
      have none : (ys.filter fun z => cmp x z == .gt) = [] := by
        simp only [List.filter_eq_nil_iff, beq_iff_eq]
        intro z hz; rw [congr_left order, first z hz]; simp
      simp only [none] at ih ⊢; simpa using ih
    | lt =>
      have all : ∀ z ∈ ys, cmp x z = .lt := fun z hz => lt_trans order (first z hz)
      have none : ∀ o, o ≠ .lt → (ys.filter fun z => cmp x z == o) = [] := by
        intro o ho
        simp only [List.filter_eq_nil_iff, beq_iff_eq]
        intro z hz; rw [all z hz]; exact ho.symm
      rw [none .gt (by decide), none .eq (by decide)] at ih ⊢
      simpa using ih

/-! ## The operations at a node

`x` is smaller than the element of the node, larger, or equal. -/

section
set_option linter.unusedSectionVars false -- Each theorem has the same two conditions.
variable {x y : a} {ls rs xs : List a} (left : ∀ l ∈ ls, cmp y l = .gt) (right : ∀ r ∈ rs, cmp y r = .lt)
include left right

omit [Std.TransCmp cmp] left right in
theorem filter_all {p : a → Bool} (h : ∀ z ∈ xs, p z = true) : xs.filter p = xs := List.filter_eq_self.mpr h
omit [Std.TransCmp cmp] left right in
theorem filter_none {p : a → Bool} (h : ∀ z ∈ xs, p z = false) : xs.filter p = [] := by
  rw [List.filter_eq_nil_iff]; intro z hz; simp [h z hz]

theorem below_lt (h : cmp x y = .lt) : below cmp x (ls ++ y :: rs) = below cmp x ls := by
  simp only [below, List.filter_append, List.filter_cons, h]
  rw [filter_none (xs := rs) (fun z hz => by rw [lt_trans h (right z hz)]; rfl)]; simp

theorem above_lt (h : cmp x y = .lt) : above cmp x (ls ++ y :: rs) = above cmp x ls ++ y :: rs := by
  simp only [above, List.filter_append, List.filter_cons, h]
  rw [filter_all (xs := rs) (fun z hz => by rw [lt_trans h (right z hz)]; rfl)]; simp

theorem below_gt (h : cmp x y = .gt) : below cmp x (ls ++ y :: rs) = ls ++ y :: below cmp x rs := by
  simp only [below, List.filter_append, List.filter_cons, h]
  rw [filter_all (xs := ls) (fun z hz => by rw [gt_of_lt (lt_trans (lt_of_gt (left z hz)) (lt_of_gt h))]; rfl)]; simp

theorem above_gt (h : cmp x y = .gt) : above cmp x (ls ++ y :: rs) = above cmp x rs := by
  simp only [above, List.filter_append, List.filter_cons, h]
  rw [filter_none (xs := ls) (fun z hz => by rw [gt_of_lt (lt_trans (lt_of_gt (left z hz)) (lt_of_gt h))]; rfl)]; simp

theorem below_eq (h : cmp x y = .eq) : below cmp x (ls ++ y :: rs) = ls := by
  simp only [below, List.filter_append, List.filter_cons, congr_left h, self]
  rw [filter_all (xs := ls) (fun z hz => by rw [left z hz]; rfl), filter_none (xs := rs) (fun z hz => by rw [right z hz]; rfl)]
  simp

theorem above_eq (h : cmp x y = .eq) : above cmp x (ls ++ y :: rs) = rs := by
  simp only [above, List.filter_append, List.filter_cons, congr_left h, self]
  rw [filter_none (xs := ls) (fun z hz => by rw [left z hz]; rfl), filter_all (xs := rs) (fun z hz => by rw [right z hz]; rfl)]
  simp

theorem insertion_lt (h : cmp x y = .lt) : insertion cmp x (ls ++ y :: rs) = insertion cmp x ls ++ y :: rs := by
  simp [insertion, below_lt left right h, above_lt left right h]
theorem insertion_gt (h : cmp x y = .gt) : insertion cmp x (ls ++ y :: rs) = ls ++ y :: insertion cmp x rs := by
  simp [insertion, below_gt left right h, above_gt left right h]
theorem insertion_eq (h : cmp x y = .eq) : insertion cmp x (ls ++ y :: rs) = ls ++ x :: rs := by
  simp [insertion, below_eq left right h, above_eq left right h]

theorem has_lt (h : cmp x y = .lt) : has cmp (ls ++ y :: rs) x = has cmp ls x := by
  have : has cmp rs x = false := has_iff_false.mpr fun z hz => by rw [lt_trans h (right z hz)]; simp
  simp [has_append, has_cons, h, this]
theorem has_gt (h : cmp x y = .gt) : has cmp (ls ++ y :: rs) x = has cmp rs x := by
  have : has cmp ls x = false := has_iff_false.mpr fun z hz => by
    rw [gt_of_lt (lt_trans (lt_of_gt (left z hz)) (lt_of_gt h))]; simp
  simp [has_append, has_cons, h, this]
omit [Std.TransCmp cmp] left right in
theorem has_eq (h : cmp x y = .eq) : has cmp (ls ++ y :: rs) x = true := by simp [has_append, has_cons, h]

omit [Std.TransCmp cmp] left right in
theorem deletion_none (h : has cmp xs x = false) : deletion cmp x xs = xs :=
  filter_all fun z hz => by simpa using has_iff_false.mp h z hz

theorem deletion_lt (h : cmp x y = .lt) : deletion cmp x (ls ++ y :: rs) = deletion cmp x ls ++ y :: rs := by
  have : deletion cmp x rs = rs := deletion_none (has_iff_false.mpr fun z hz => by rw [lt_trans h (right z hz)]; simp)
  simp only [deletion] at this ⊢
  simp [List.filter_append, h, this]
theorem deletion_gt (h : cmp x y = .gt) : deletion cmp x (ls ++ y :: rs) = ls ++ y :: deletion cmp x rs := by
  have : deletion cmp x ls = ls := deletion_none (has_iff_false.mpr fun z hz => by
    rw [gt_of_lt (lt_trans (lt_of_gt (left z hz)) (lt_of_gt h))]; simp)
  simp only [deletion] at this ⊢
  simp [List.filter_append, h, this]
theorem deletion_eq (h : cmp x y = .eq) : deletion cmp x (ls ++ y :: rs) = ls ++ rs := by
  simp only [deletion, List.filter_append, List.filter_cons, congr_left h, self]
  rw [filter_all (xs := ls) (fun z hz => by rw [left z hz]; rfl), filter_all (xs := rs) (fun z hz => by rw [right z hz]; rfl)]
  simp
end

/-! ## The number of elements after an operation -/

omit [Std.TransCmp cmp] in
theorem length_below : (below cmp x xs).length ≤ xs.length := List.length_filter_le ..
omit [Std.TransCmp cmp] in
theorem length_above : (above cmp x xs).length ≤ xs.length := List.length_filter_le ..

theorem Sorted.one_equal (h : Sorted cmp xs) : (xs.filter fun y => cmp x y == .eq).length ≤ 1 := by
  have sorted : Sorted cmp (xs.filter fun y => cmp x y == .eq) := h.filter
  have equal : ∀ y ∈ xs.filter fun y => cmp x y == .eq, cmp x y = .eq := by simp
  generalize (xs.filter fun y => cmp x y == .eq) = ys at sorted equal
  match ys with
  | [] => simp
  | [_] => simp
  | y :: z :: _ =>
    have smaller := (List.pairwise_cons.mp sorted).1 z (by simp)
    rw [← congr_left (equal y (by simp)), equal z (by simp)] at smaller
    contradiction

theorem Sorted.length_divide (h : Sorted cmp xs) (x : a) :
    (below cmp x xs).length + (above cmp x xs).length ≤ xs.length ∧
      xs.length ≤ (below cmp x xs).length + (above cmp x xs).length + 1 := by
  have total := congrArg List.length (h.divide x)
  have := h.one_equal (x := x)
  simp only [List.length_append] at total
  omega

theorem Sorted.length_insertion (h : Sorted cmp xs) (x : a) :
    xs.length ≤ (Containers.insertion cmp x xs).length ∧ (Containers.insertion cmp x xs).length ≤ xs.length + 1 := by
  have := h.length_divide x
  simp only [Containers.insertion, List.length_append, List.length_cons]
  omega

theorem Sorted.deletion_eq_append (h : Sorted cmp xs) (x : a) :
    Containers.deletion cmp x xs = below cmp x xs ++ above cmp x xs := by
  conv => lhs; rw [h.divide x]
  simp only [Containers.deletion, List.filter_append]
  rw [filter_all (xs := below cmp x xs) (fun z hz => by rw [(mem_below.mp hz).2]; rfl),
    filter_all (xs := above cmp x xs) (fun z hz => by rw [(mem_above.mp hz).2]; rfl),
    filter_none (xs := xs.filter _) (fun z hz => by simp only [List.mem_filter, beq_iff_eq] at hz; rw [hz.2]; rfl)]
  simp

theorem Sorted.length_deletion (h : Sorted cmp xs) (x : a) :
    (Containers.deletion cmp x xs).length ≤ xs.length ∧ xs.length ≤ (Containers.deletion cmp x xs).length + 1 := by
  have := h.length_divide x
  simp only [h.deletion_eq_append, List.length_append]
  omega

/-! ## Membership after an operation -/

theorem has_congr (h : cmp x y = .eq) : has cmp xs x = has cmp xs y := by simp [has, congr_left h]

theorem has_insertion : has cmp (insertion cmp x xs) y = (cmp x y == .eq || has cmp xs y) := by
  rw [Bool.eq_iff_iff]
  simp only [has_iff, mem_insertion, Bool.or_eq_true, beq_iff_eq]
  constructor
  · rintro ⟨z, rfl | ⟨hz, _⟩, same⟩
    · exact .inl (eq_symm same)
    · exact .inr ⟨z, hz, same⟩
  · rintro (same | ⟨z, hz, same⟩)
    · exact ⟨x, .inl rfl, eq_symm same⟩
    · by_cases h : cmp x z = .eq
      · exact ⟨x, .inl rfl, by rw [congr_right h, same]⟩
      · exact ⟨z, .inr ⟨hz, h⟩, same⟩

theorem has_deletion : has cmp (deletion cmp x xs) y = (cmp x y != .eq && has cmp xs y) := by
  rw [Bool.eq_iff_iff]
  simp only [has_iff, mem_deletion, Bool.and_eq_true, bne_iff_ne]
  constructor
  · rintro ⟨z, ⟨hz, other⟩, same⟩
    exact ⟨fun h => other (by rw [congr_left h, same]), z, hz, same⟩
  · rintro ⟨other, z, hz, same⟩
    exact ⟨z, ⟨hz, fun h => other (by rw [← h]; exact congr_right same)⟩, same⟩

theorem has_below (h : cmp x z = .gt) : has cmp (below cmp x xs) z = has cmp xs z := by
  rw [Bool.eq_iff_iff]
  simp only [has_iff, mem_below]
  exact ⟨fun ⟨y, ⟨hy, _⟩, same⟩ => ⟨y, hy, same⟩, fun ⟨y, hy, same⟩ => ⟨y, ⟨hy, by rw [← congr_right same]; exact h⟩, same⟩⟩

theorem has_above (h : cmp x z = .lt) : has cmp (above cmp x xs) z = has cmp xs z := by
  rw [Bool.eq_iff_iff]
  simp only [has_iff, mem_above]
  exact ⟨fun ⟨y, ⟨hy, _⟩, same⟩ => ⟨y, hy, same⟩, fun ⟨y, hy, same⟩ => ⟨y, ⟨hy, by rw [← congr_right same]; exact h⟩, same⟩⟩

omit [Std.TransCmp cmp] in
theorem has_filter {p : a → Bool} (same : ∀ y z, cmp y z = .eq → p y = p z) :
    has cmp (xs.filter p) x = (p x && has cmp xs x) := by
  rw [Bool.eq_iff_iff]
  simp only [has_iff, List.mem_filter, Bool.and_eq_true]
  exact ⟨fun ⟨y, ⟨hy, keep⟩, h⟩ => ⟨by rw [same _ _ h]; exact keep, y, hy, h⟩,
    fun ⟨keep, y, hy, h⟩ => ⟨y, ⟨hy, by rw [← same _ _ h]; exact keep⟩, h⟩⟩

/-! ## Two lists -/

/-- The difference of a list with the elements of a tree. -/
theorem Sorted.difference_node (h : Sorted cmp xs) (left : ∀ l ∈ ls, cmp y l = .gt) (right : ∀ r ∈ rs, cmp y r = .lt) :
    xs.filter (fun x => !has cmp (ls ++ y :: rs) x) =
      (below cmp y xs).filter (fun x => !has cmp ls x) ++ (above cmp y xs).filter (fun x => !has cmp rs x) := by
  conv => lhs; rw [h.divide y]
  simp only [List.filter_append]
  rw [filter_none (xs := xs.filter _) (fun z hz => by
    simp only [List.mem_filter, beq_iff_eq] at hz
    simp [has_append, has_cons, eq_symm hz.2])]
  rw [List.append_nil]
  congr 1
  · exact List.filter_congr fun z hz => by rw [has_lt left right (lt_of_gt (mem_below.mp hz).2)]
  · exact List.filter_congr fun z hz => by rw [has_gt left right (gt_of_lt (mem_above.mp hz).2)]

/-- `zs` has all elements of `xs`, and the elements of `ys` that have no equal
element in `xs`. -/
def IsUnion (cmp : a → a → Ordering) (xs ys zs : List a) : Prop :=
  Sorted cmp zs ∧ ∀ z, z ∈ zs ↔ z ∈ xs ∨ z ∈ ys ∧ has cmp xs z = false

theorem IsUnion.has (h : IsUnion cmp xs ys zs) : has cmp zs x = (has cmp xs x || has cmp ys x) := by
  rw [Bool.eq_iff_iff]
  simp only [Bool.or_eq_true]
  constructor
  · intro found
    obtain ⟨z, hz, same⟩ := has_iff.mp found
    rcases (h.2 z).mp hz with hz | ⟨hz, _⟩
    · exact .inl (has_iff.mpr ⟨z, hz, same⟩)
    · exact .inr (has_iff.mpr ⟨z, hz, same⟩)
  · intro found
    by_cases first : Containers.has cmp xs x = true
    · obtain ⟨z, hz, same⟩ := has_iff.mp first
      exact has_iff.mpr ⟨z, (h.2 z).mpr (.inl hz), same⟩
    · obtain ⟨z, hz, same⟩ := has_iff.mp (found.resolve_left first)
      exact has_iff.mpr ⟨z, (h.2 z).mpr (.inr ⟨hz, by rw [← has_congr same]; simpa using first⟩), same⟩

/-- The union at a node: the second list is divided at the element of the node. -/
theorem IsUnion.node (left : ∀ l ∈ ls, cmp y l = .gt) (right : ∀ r ∈ rs, cmp y r = .lt)
    (lower : IsUnion cmp ls (below cmp y ys) us) (upper : IsUnion cmp rs (above cmp y ys) vs) :
    IsUnion cmp (ls ++ y :: rs) ys (us ++ y :: vs) := by
  refine ⟨sorted_node.mpr ⟨lower.1, upper.1, fun z hz => ?_, fun z hz => ?_⟩, fun z => ?_⟩
  · rcases (lower.2 z).mp hz with h | ⟨h, _⟩
    · exact left z h
    · exact (mem_below.mp h).2
  · rcases (upper.2 z).mp hz with h | ⟨h, _⟩
    · exact right z h
    · exact (mem_above.mp h).2
  · simp only [List.mem_append, List.mem_cons, lower.2, upper.2, mem_below, mem_above]
    cases order : cmp z y
    · simp only [has_lt left right order, gt_of_lt order]; simp [or_assoc, or_comm, or_left_comm]
    · simp only [has_eq order, eq_symm order]; simp
    · simp only [has_gt left right order, lt_of_gt order]; simp [or_assoc]

/-! ## The insertion of a list of elements -/

theorem Sorted.insertions {ys : List a} (h : Sorted cmp xs) :
    Sorted cmp (ys.foldl (fun xs y => Containers.insertion cmp y xs) xs) ∧
      (ys.foldl (fun xs y => Containers.insertion cmp y xs) xs).length ≤ xs.length + ys.length := by
  induction ys generalizing xs with
  | nil => exact ⟨h, by simp⟩
  | cons y ys ih =>
    have step := ih (h.insertion (x := y))
    have := (h.length_insertion y).2
    exact ⟨step.1, by have := step.2; simp only [List.foldl_cons, List.length_cons]; omega⟩

theorem has_insertions {ys : List a} : has cmp (ys.foldl (fun xs y => insertion cmp y xs) xs) x = (has cmp ys x || has cmp xs x) := by
  induction ys generalizing xs with
  | nil => simp
  | cons y ys ih =>
    rw [List.foldl_cons, ih, has_insertion, has_cons]
    have : (cmp y x == .eq) = (cmp x y == .eq) := by
      rw [Bool.eq_iff_iff]; simp only [beq_iff_eq]; exact ⟨eq_symm, eq_symm⟩
    rw [this]
    cases has cmp ys x <;> cases (cmp x y == .eq) <;> rfl

end Fc.Containers
