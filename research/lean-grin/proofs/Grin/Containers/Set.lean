import Grin.Containers.Order
import Grin.Containers.Sorted
import Grin.Containers.Stack
import Grin.Containers.Tree

/-!
# The meaning of the operations of `Data.Set`

Each theorem is about one generated function. It says that the function has a
result, that the result is a valid tree, and which elements it has. The elements
come from the functions on sorted lists in `Sorted.lean`.
-/

namespace Fc
open Data.Set.Internal GHC.Types Utils.Containers.Internal.Strict Containers

variable {a : Type} {dOrd : GHC.Classes.«$Dict$Ord» a} {cmp : a → a → _root_.Ordering} [Std.TransCmp cmp]

/-- The Haskell value of a truth value. -/
def Containers.boolean (b : _root_.Bool) : GHC.Types.Bool := if b then .True else .False

/-- Compare `x` with the element of a node: `x` is smaller, equal, or larger. -/
macro "compare_keys " orders:ident x:term:max y:term:max " with " order:ident : tactic => `(tactic| (
  simp only [($orders $x $y), Option.bind_some]
  cases $order:ident : _ <;> simp only [ordering]))

theorem same_tree {x y : a} (h : «isTrue#» (Primop.«reallyUnsafePtrEquality#» a a x y) = .True) : x = y := by
  apply Primop.equal_of_same_address
  simp only [«isTrue#»] at h
  split at h
  · assumption
  · contradiction

omit [Std.TransCmp cmp] in
theorem Set.sorted_node [Std.TransCmp cmp] {l r : Set a} (h : Sorted cmp (Set.Bin s x l r).toList) :
    Sorted cmp l.toList ∧ Sorted cmp r.toList ∧ (∀ y ∈ l.toList, cmp x y = .gt) ∧ (∀ y ∈ r.toList, cmp x y = .lt) :=
  Containers.sorted_node.mp h

/-! ## Questions about a set -/

theorem member_eq (orders : Orders dOrd cmp) {t : Set a} (sorted : Sorted cmp t.toList) :
    «member.go» a dOrd x t = some (boolean (has cmp t.toList x)) := by
  induction t with
  | Tip => rw [«member.go».eq_def]; rfl
  | Bin s y l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    rw [«member.go».eq_def]
    simp only [orders x y, Option.bind_some, Set.toList]
    cases order : cmp x y <;> simp only [ordering]
    · rw [ihl sl, has_lt left right order]
    · rw [has_eq order]; rfl
    · rw [ihr sr, has_gt left right order]

theorem notMember_eq (orders : Orders dOrd cmp) {t : Set a} (sorted : Sorted cmp t.toList) :
    notMember a dOrd x t = some (boolean (!has cmp t.toList x)) := by
  simp only [notMember, member_eq orders sorted, Option.bind_some]
  cases has cmp t.toList x <;> rfl

omit [Std.TransCmp cmp] in
/-- `foldr` uses the elements from right to left. -/
theorem setFoldr_eq {b : Type} {f : a → Option (b → Option b)} {start : b} {t : Set a} :
    «foldr.go» a b f start t =
      t.toList.foldr (fun x (rest : Option b) => rest.bind fun v => (f x).bind fun g => g v) (some start) := by
  induction t generalizing start with
  | Tip => rw [«foldr.go».eq_def]; rfl
  | Bin s y l r ihl ihr =>
    rw [«foldr.go».eq_def]
    simp only [Set.toList, List.foldr_append, List.foldr_cons, ← ihr]
    generalize (Option.bind («foldr.go» a b f start r) fun v => (f y).bind fun g => g v) = middle
    cases middle with
    | none =>
      simp only [Option.bind_none]
      induction l.toList with
      | nil => rfl
      | cons x xs ih => simp [← ih]
    | some v => simp only [Option.bind_some, ihl]

/-! ## One element -/

theorem insert_builds (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) {b : Type} {unused : b} :
    Builds («insert.go» b unused a dOrd x x t) (insertion cmp x t.toList) := by
  induction t with
  | Tip => rw [«insert.go».eq_def]; exact singleton_builds x
  | Bin s y l r ihl ihr =>
    have whole := valid
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    have nl := sl.length_insertion x
    have nr := sr.length_insertion x
    simp only [Set.length_toList] at nl nr
    simp only [Set.count, Set.Balanced] at small balance
    rw [«insert.go».eq_def]
    simp only [orders x y, Option.bind_some, Set.toList]
    cases order : cmp x y <;> simp only [ordering]
    · rw [insertion_lt left right order]
      take ihl hl sl (by omega) with v valid elements count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact balanceL_builds valid hr (by simp only [Heavy]; omega) (by omega)
    · rw [insertion_eq left right order]
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, rfl⟩
      · exact bin_builds hl hr balance size
    · rw [insertion_gt left right order]
      take ihr hr sr (by omega) with v valid elements count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact balanceR_builds hl valid (by simp only [Heavy]; omega) (by omega)

/-- `insertR` keeps an equal element of the set. -/
theorem insertR_builds (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) {b : Type} {unused : b} :
    Builds («insertR.go» b unused a dOrd x x t) (bif has cmp t.toList x then t.toList else insertion cmp x t.toList) := by
  induction t with
  | Tip => rw [«insertR.go».eq_def]; exact singleton_builds x
  | Bin s y l r ihl ihr =>
    have whole := valid
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    have nl := sl.length_insertion x
    have nr := sr.length_insertion x
    simp only [Set.length_toList] at nl nr
    simp only [Set.count, Set.Balanced] at small balance
    rw [«insertR.go».eq_def]
    simp only [orders x y, Option.bind_some, Set.toList]
    cases order : cmp x y <;> simp only [ordering]
    · rw [insertion_lt left right order, has_lt left right order]
      take ihl hl sl (by omega) with v valid elements count
      cases found : has cmp l.toList x <;> simp only [found, cond, Set.length_toList] at elements count ⊢ <;> split
      all_goals first
        | (next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩)
        | (have := balanceL_builds (x := y) valid hr (by simp only [Heavy]; omega) (by omega)
           rwa [elements] at this)
    · rw [has_eq order]; exact ⟨_, rfl, whole, rfl⟩
    · rw [insertion_gt left right order, has_gt left right order]
      take ihr hr sr (by omega) with v valid elements count
      cases found : has cmp r.toList x <;> simp only [found, cond, Set.length_toList] at elements count ⊢ <;> split
      all_goals first
        | (next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩)
        | (have := balanceR_builds (x := y) hl valid (by simp only [Heavy]; omega) (by omega)
           rwa [elements] at this)

theorem delete_builds (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count < limit) : Builds («delete.go» a dOrd x t) (deletion cmp x t.toList) := by
  induction t with
  | Tip => rw [«delete.go».eq_def]; exact ⟨_, rfl, trivial, rfl⟩
  | Bin s y l r ihl ihr =>
    have whole := valid
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    have nl := sl.length_deletion x
    have nr := sr.length_deletion x
    simp only [Set.length_toList] at nl nr
    simp only [Set.count, Set.Balanced] at small balance
    rw [«delete.go».eq_def]
    simp only [orders x y, Option.bind_some, Set.toList]
    cases order : cmp x y <;> simp only [ordering]
    · rw [deletion_lt left right order]
      take ihl hl sl (by omega) with v valid elements count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact balanceR_builds valid hr (by simp only [Heavy]; omega) (by omega)
    · rw [deletion_eq left right order]
      exact glue_builds hl hr balance (by omega)
    · rw [deletion_gt left right order]
      take ihr hr sr (by omega) with v valid elements count
      split
      · next same => cases same_tree same; exact ⟨_, rfl, whole, by rw [← elements]; rfl⟩
      · rw [← elements]
        exact balanceL_builds hl valid (by simp only [Heavy]; omega) (by omega)

/-! ## The two sides of an element -/

theorem splitMember_go_eq (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) : ∃ lt gt, «splitMember.go» a dOrd x t = some (.TripleS lt (boolean (has cmp t.toList x)) gt) ∧
      lt.Valid ∧ gt.Valid ∧ lt.toList = below cmp x t.toList ∧ gt.toList = above cmp x t.toList := by
  induction t with
  | Tip => exact ⟨.Tip, .Tip, by rw [«splitMember.go».eq_def]; rfl, trivial, trivial, rfl, rfl⟩
  | Bin s y l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    simp only [Set.count, Set.Balanced] at small balance
    rw [«splitMember.go».eq_def]
    simp only [orders x y, Option.bind_some, Set.toList]
    cases order : cmp x y <;> simp only [ordering]
    · obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := ihl hl sl (by omega)
      have count := count_of upper
      have := length_above (cmp := cmp) (x := x) (xs := l.toList)
      rw [Set.length_toList] at this
      simp only [eq, Option.bind_some]
      take linkR_builds (x := y) hgt hr (by omega) (by omega) with v valid elements count'
      exact ⟨lt, v, by rw [has_lt left right order]; rfl, hlt, valid, by rw [lower, below_lt left right order],
        by rw [elements, upper, above_lt left right order]⟩
    · exact ⟨l, r, by rw [has_eq order]; rfl, hl, hr, by rw [below_eq left right order], by rw [above_eq left right order]⟩
    · obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := ihr hr sr (by omega)
      have count := count_of lower
      have := length_below (cmp := cmp) (x := x) (xs := r.toList)
      rw [Set.length_toList] at this
      simp only [eq, Option.bind_some]
      take linkL_builds (x := y) hl hlt (by omega) (by omega) with v valid elements count'
      exact ⟨v, gt, by rw [has_gt left right order]; rfl, valid, hgt, by rw [elements, lower, below_gt left right order],
        by rw [upper, above_gt left right order]⟩

theorem splitMember_eq (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) : ∃ lt gt, splitMember a dOrd x t = some (.«(,,)» lt (boolean (has cmp t.toList x)) gt) ∧
      lt.Valid ∧ gt.Valid ∧ lt.toList = below cmp x t.toList ∧ gt.toList = above cmp x t.toList := by
  obtain ⟨lt, gt, eq, rest⟩ := splitMember_go_eq (x := x) orders valid sorted small
  exact ⟨lt, gt, by simp only [splitMember, eq, Option.bind_some], rest⟩

theorem splitS_eq (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) : ∃ lt gt, splitS a dOrd x t = some (.«:*:» lt gt) ∧
      lt.Valid ∧ gt.Valid ∧ lt.toList = below cmp x t.toList ∧ gt.toList = above cmp x t.toList := by
  induction t with
  | Tip => exact ⟨.Tip, .Tip, by rw [splitS.eq_def]; rfl, trivial, trivial, rfl, rfl⟩
  | Bin s y l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    obtain ⟨size, balance, hl, hr⟩ := valid
    simp only [Set.count, Set.Balanced] at small balance
    rw [splitS.eq_def]
    simp only [orders x y, Option.bind_some, Set.toList]
    cases order : cmp x y <;> simp only [ordering]
    · obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := ihl hl sl (by omega)
      have count := count_of upper
      have := length_above (cmp := cmp) (x := x) (xs := l.toList)
      rw [Set.length_toList] at this
      simp only [eq, Option.bind_some]
      take linkR_builds (x := y) hgt hr (by omega) (by omega) with v valid elements count'
      exact ⟨lt, v, rfl, hlt, valid, by rw [lower, below_lt left right order],
        by rw [elements, upper, above_lt left right order]⟩
    · exact ⟨l, r, rfl, hl, hr, by rw [below_eq left right order], by rw [above_eq left right order]⟩
    · obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := ihr hr sr (by omega)
      have count := count_of lower
      have := length_below (cmp := cmp) (x := x) (xs := r.toList)
      rw [Set.length_toList] at this
      simp only [eq, Option.bind_some]
      take linkL_builds (x := y) hl hlt (by omega) (by omega) with v valid elements count'
      exact ⟨v, gt, rfl, valid, hgt, by rw [elements, lower, below_gt left right order],
        by rw [upper, above_gt left right order]⟩

theorem split_eq (orders : Orders dOrd cmp) {t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) : ∃ lt gt, split a dOrd x t = some (.«(,)» lt gt) ∧
      lt.Valid ∧ gt.Valid ∧ lt.toList = below cmp x t.toList ∧ gt.toList = above cmp x t.toList := by
  obtain ⟨lt, gt, eq, rest⟩ := splitS_eq (x := x) orders valid sorted small
  exact ⟨lt, gt, by simp only [split, eq, Option.bind_some, toPair], rest⟩

/-! ## Two sets -/

theorem count_one {t : Set a} (h : t.count = 1) : ∃ x, t.toList = [x] := by
  have := Set.length_toList t
  rw [h] at this
  exact List.length_eq_one_iff.mp this

theorem disjoint_eq (orders : Orders dOrd cmp) {s t : Set a} (validS : s.Valid) (sortedS : Sorted cmp s.toList)
    (valid : t.Valid) (sorted : Sorted cmp t.toList) (smallS : s.count < limit) (small : t.count + 1 < limit) :
    disjoint a dOrd s t = some (boolean (s.toList.all fun x => !has cmp t.toList x)) := by
  induction s generalizing t with
  | Tip => rw [disjoint.eq_def]; rfl
  | Bin size x l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sortedS
    obtain ⟨eqSize, balance, hl, hr⟩ := validS
    simp only [Set.count] at smallS
    rw [disjoint.eq_def]
    cases t with
    | Tip => simp [Set.toList, boolean]
    | Bin s' y l' r' =>
      dsimp only
      calculate
      rw [eqSize, int_one]
      simp only [limit] at smallS
      simp (disch := omega) only [int_inj]
      split <;> simp only [test_true, test_false] at *
      · next one =>
        rw [notMember_eq orders sorted]
        simp only [Set.toList, Set.toList_nil (t := l) (by omega), Set.toList_nil (t := r) (by omega)]
        simp
      · obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := splitMember_eq (x := x) orders valid sorted small
        have countL := count_of lower
        have countU := count_of upper
        have := length_below (cmp := cmp) (x := x) (xs := (Set.Bin s' y l' r').toList)
        have := length_above (cmp := cmp) (x := x) (xs := (Set.Bin s' y l' r').toList)
        simp only [Set.length_toList] at *
        simp only [eq, Option.bind_some]
        rw [ihl hl sl hlt (lower ▸ sorted.filter) (by simp only [limit]; omega) (by omega),
          ihr hr sr hgt (upper ▸ sorted.filter) (by simp only [limit]; omega) (by omega)]
        generalize (Set.Bin s' y l' r').toList = ys at *
        have allL : (l.toList.all fun z => !has cmp lt.toList z) = l.toList.all fun z => !has cmp ys z := by
          rw [Bool.eq_iff_iff]; simp only [List.all_eq_true]
          exact ⟨fun h z hz => by rw [← has_below (left z hz), ← lower]; exact h z hz,
            fun h z hz => by rw [lower, has_below (left z hz)]; exact h z hz⟩
        have allR : (r.toList.all fun z => !has cmp gt.toList z) = r.toList.all fun z => !has cmp ys z := by
          rw [Bool.eq_iff_iff]; simp only [List.all_eq_true]
          exact ⟨fun h z hz => by rw [← has_above (right z hz), ← upper]; exact h z hz,
            fun h z hz => by rw [upper, has_above (right z hz)]; exact h z hz⟩
        rw [allL, allR]
        simp only [Set.toList, List.all_append, List.all_cons, Option.bind_some]
        cases has cmp ys x <;> cases (l.toList.all fun z => !has cmp ys z) <;> cases (r.toList.all fun z => !has cmp ys z) <;> rfl

theorem intersection_builds (orders : Orders dOrd cmp) {s t : Set a} (validS : s.Valid) (sortedS : Sorted cmp s.toList)
    (valid : t.Valid) (sorted : Sorted cmp t.toList) (smallS : s.count + 1 < limit) (small : t.count + 1 < limit) :
    Builds (intersection a dOrd s t) (s.toList.filter (has cmp t.toList)) := by
  induction s generalizing t with
  | Tip => rw [intersection.eq_def]; exact ⟨_, rfl, trivial, rfl⟩
  | Bin size x l r ihl ihr =>
    have whole := validS
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sortedS
    obtain ⟨eqSize, balance, hl, hr⟩ := validS
    simp only [Set.count] at smallS
    rw [intersection.eq_def]
    cases t with
    | Tip => exact ⟨_, rfl, trivial, by simp [Set.toList]⟩
    | Bin s' y l' r' =>
      dsimp only
      obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := splitMember_eq (x := x) orders valid sorted small
      have countL := count_of lower
      have countU := count_of upper
      have := length_below (cmp := cmp) (x := x) (xs := (Set.Bin s' y l' r').toList)
      have := length_above (cmp := cmp) (x := x) (xs := (Set.Bin s' y l' r').toList)
      simp only [Set.length_toList] at *
      simp only [eq, Option.bind_some]
      take ihl hl sl hlt (lower ▸ sorted.filter) (by omega) (by omega) with v1 valid1 elements1 count1
      take ihr hr sr hgt (upper ▸ sorted.filter) (by omega) (by omega) with v2 valid2 elements2 count2
      generalize (Set.Bin s' y l' r').toList = ys at *
      have le1 := List.length_filter_le (has cmp lt.toList) l.toList
      have le2 := List.length_filter_le (has cmp gt.toList) r.toList
      rw [Set.length_toList] at le1 le2
      have keepL : l.toList.filter (has cmp lt.toList) = l.toList.filter (has cmp ys) :=
        List.filter_congr fun z hz => by rw [lower, has_below (left z hz)]
      have keepR : r.toList.filter (has cmp gt.toList) = r.toList.filter (has cmp ys) :=
        List.filter_congr fun z hz => by rw [upper, has_above (right z hz)]
      rw [keepL] at elements1
      rw [keepR] at elements2
      simp only [Set.toList, List.filter_append, List.filter_cons, ← elements1, ← elements2]
      cases has cmp ys x <;> simp only [boolean, _root_.Bool.false_eq_true, ite_true, ite_false]
      · exact link2_builds valid1 valid2 (by omega)
      · split
        · next same =>
          split at same
          · contradiction
          · next same' => cases same_tree same'; cases same_tree same; exact ⟨_, rfl, whole, rfl⟩
        · exact link_builds valid1 valid2 (by omega)

theorem difference_builds (orders : Orders dOrd cmp) {s t : Set a} (validS : s.Valid) (sortedS : Sorted cmp s.toList)
    (sorted : Sorted cmp t.toList) (smallS : s.count + 1 < limit) :
    Builds (difference a dOrd s t) (s.toList.filter fun x => !has cmp t.toList x) := by
  induction t generalizing s with
  | Tip =>
    refine ⟨s, by rw [difference.eq_def]; cases s <;> rfl, validS, (filter_all fun _ _ => rfl).symm⟩
  | Bin size y l r ihl ihr =>
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sorted
    rw [difference.eq_def]
    cases s with
    | Tip => exact ⟨_, rfl, trivial, rfl⟩
    | Bin s' x l' r' =>
      dsimp only
      obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := split_eq (x := y) orders validS sortedS smallS
      have countL := count_of lower
      have countU := count_of upper
      have := sortedS.length_divide y
      simp only [Set.length_toList] at *
      simp only [eq, Option.bind_some]
      take ihr hgt (upper ▸ sortedS.filter) sr (by omega) with v2 valid2 elements2 count2
      take ihl hlt (lower ▸ sortedS.filter) sl (by omega) with v1 valid1 elements1 count1
      have le1 := List.length_filter_le (fun x => !has cmp l.toList x) lt.toList
      have le2 := List.length_filter_le (fun x => !has cmp r.toList x) gt.toList
      rw [Set.length_toList] at le1 le2
      rw [size_eq validS, size_eq valid1, size_eq valid2]
      calculate; counts
      simp only [limit] at smallS
      simp (disch := omega) only [int_inj]
      have node := sortedS.difference_node left right
      rw [← lower, ← upper, ← elements1, ← elements2] at node
      split <;> simp only [test_true, test_false] at *
      · next all =>
        refine ⟨_, rfl, validS, ?_⟩
        refine (List.filter_sublist.eq_of_length ?_).symm
        show (List.filter (fun x => !has cmp (l.toList ++ y :: r.toList) x) _).length = _
        rw [node, List.length_append, Set.length_toList, Set.length_toList, Set.length_toList, all]
      · have := link2_builds valid1 valid2 (by simp only [limit]; omega)
        rw [← node] at this
        exact this

/-- A valid tree with the elements of two sets. The first set has priority. -/
def BuildsUnion (cmp : a → a → _root_.Ordering) (result : Option (Set a)) (s t : Set a) : Prop :=
  ∃ u, result = some u ∧ u.Valid ∧ IsUnion cmp s.toList t.toList u.toList ∧ u.count ≤ s.count + t.count

theorem insertR_union (orders : Orders dOrd cmp) {s t : Set a} (valid : s.Valid) (sorted : Sorted cmp s.toList)
    (small : s.count + 1 < limit) (one : t.toList = [x]) :
    BuildsUnion cmp («insertR.go» a x a dOrd x x s) s t := by
  obtain ⟨u, eq, validU, elements⟩ := insertR_builds (x := x) (unused := x) orders valid sorted small
  have count := count_of elements
  have countT := count_of one
  refine ⟨u, eq, validU, ?_⟩
  rw [elements, one]
  cases found : has cmp s.toList x <;> simp only [found, cond] at count ⊢
  · have := (sorted.length_insertion x).2
    refine ⟨⟨sorted.insertion, fun z => ?_⟩, by simp only [Set.length_toList, List.length_singleton] at *; omega⟩
    rw [mem_insertion, List.mem_singleton]
    constructor
    · rintro (rfl | ⟨hz, _⟩)
      · exact .inr ⟨rfl, found⟩
      · exact .inl hz
    · rintro (hz | ⟨rfl, _⟩)
      · exact .inr ⟨hz, has_iff_false.mp found z hz⟩
      · exact .inl rfl
  · refine ⟨⟨sorted, fun z => ?_⟩, by simp only [Set.length_toList] at *; omega⟩
    rw [List.mem_singleton]
    constructor
    · exact .inl
    · rintro (hz | ⟨rfl, missing⟩)
      · exact hz
      · rw [found] at missing; contradiction

theorem insert_union (orders : Orders dOrd cmp) {s t : Set a} (valid : t.Valid) (sorted : Sorted cmp t.toList)
    (small : t.count + 1 < limit) (one : s.toList = [x]) :
    BuildsUnion cmp («insert.go» a x a dOrd x x t) s t := by
  obtain ⟨u, eq, validU, elements⟩ := insert_builds (x := x) (unused := x) orders valid sorted small
  have count := count_of elements
  have countS := count_of one
  have := (sorted.length_insertion x).2
  refine ⟨u, eq, validU, ?_⟩
  rw [elements, one]
  refine ⟨⟨sorted.insertion, fun z => ?_⟩, by simp only [Set.length_toList, List.length_singleton] at *; omega⟩
  rw [mem_insertion, List.mem_singleton]
  refine or_congr Iff.rfl (and_congr Iff.rfl ?_)
  simp only [has_cons, has_nil, Bool.or_false, beq_eq_false_iff_ne]
  exact ⟨fun h h' => h (eq_symm h'), fun h h' => h (eq_symm h')⟩

theorem union_builds (orders : Orders dOrd cmp) {s t : Set a} (validS : s.Valid) (sortedS : Sorted cmp s.toList)
    (valid : t.Valid) (sorted : Sorted cmp t.toList) (small : s.count + t.count + 1 < limit) :
    BuildsUnion cmp (union a dOrd s t) s t := by
  have emptyT : ∀ {s : Set a}, s.Valid → Sorted cmp s.toList → BuildsUnion cmp (some s) s .Tip := fun {s} hv hs =>
    ⟨s, rfl, hv, ⟨hs, fun z => by simp [Set.toList]⟩, by omega⟩
  induction s generalizing t with
  | Tip =>
    rw [union.eq_def]
    cases t with
    | Tip => exact emptyT validS sortedS
    | Bin s' y l' r' =>
      have whole : BuildsUnion cmp (some (Set.Bin s' y l' r')) .Tip (Set.Bin s' y l' r') :=
        ⟨_, rfl, valid, ⟨sorted, fun z => by simp [Set.toList]⟩, by simp only [Set.count]; omega⟩
      dsimp only
      split
      · next one =>
        obtain ⟨size', _, hl', hr'⟩ := valid
        simp only [int_eq, test_true, size', int_one] at one
        simp only [Set.count, limit] at small
        rw [int_inj (by omega) (by omega)] at one
        exact insertR_union orders validS sortedS (by simp only [Set.count, limit]; omega)
          (by simp only [Set.toList, Set.toList_nil (t := l') (by omega), Set.toList_nil (t := r') (by omega)]; rfl)
      · exact whole
  | Bin size x l r ihl ihr =>
    have whole := validS
    obtain ⟨sl, sr, left, right⟩ := Set.sorted_node sortedS
    obtain ⟨eqSize, balance, hl, hr⟩ := validS
    cases t with
    | Tip => rw [union.eq_def]; exact emptyT whole sortedS
    | Bin s' y l' r' =>
    obtain ⟨lt, gt, eq, hlt, hgt, lower, upper⟩ := splitS_eq (x := x) orders valid sorted (by omega)
    have countL := count_of lower
    have countU := count_of upper
    have := sorted.length_divide x
    have countT := Set.length_toList (Set.Bin s' y l' r')
    have countWhole : (Set.Bin size x l r).count = l.count + r.count + 1 := rfl
    obtain ⟨v2, eq2, valid2, union2, count2⟩ := ihr (t := gt) hr sr hgt (upper ▸ sorted.filter) (by omega)
    obtain ⟨v1, eq1, valid1, union1, count1⟩ := ihl (t := lt) hl sl hlt (lower ▸ sorted.filter) (by omega)
    have joined : IsUnion cmp (Set.Bin size x l r).toList (Set.Bin s' y l' r').toList (v1.toList ++ x :: v2.toList) :=
      .node left right (lower ▸ union1) (upper ▸ union2)
    rw [union.eq_def]
    simp only [share, eq, Option.bind_some, eq1, eq2]
    have general : ∀ same : GHC.Types.Bool, (same = .True → v1 = l ∧ v2 = r) →
        BuildsUnion cmp (match same with | .True => some (Set.Bin size x l r) | .False => link a x v1 v2)
          (Set.Bin size x l r) (Set.Bin s' y l' r') := by
      intro same equal
      cases same
      · take link_builds (x := x) valid1 valid2 (by omega) with v valid' elements count
        exact ⟨v, rfl, valid', elements ▸ joined, by omega⟩
      · obtain ⟨rfl, rfl⟩ := equal rfl
        exact ⟨_, rfl, whole, joined, by omega⟩
    split
    · next one =>
      obtain ⟨size', _, hl', hr'⟩ := valid
      simp only [int_eq, test_true, size', int_one] at one
      simp only [Set.count, limit] at small
      rw [int_inj (by omega) (by omega)] at one
      exact insertR_union orders whole sortedS (by simp only [Set.count, limit]; omega)
        (by simp only [Set.toList, Set.toList_nil (t := l') (by omega), Set.toList_nil (t := r') (by omega)]; rfl)
    · split
      · next one =>
        simp only [int_eq, test_true, eqSize, int_one] at one
        simp only [Set.count, limit] at small
        rw [int_inj (by omega) (by omega)] at one
        exact insert_union orders valid sorted (by simp only [Set.count, limit]; omega)
          (by simp only [Set.toList, Set.toList_nil (t := l) (by omega), Set.toList_nil (t := r) (by omega)]; rfl)
      · refine general _ fun same => ?_
        split at same
        · contradiction
        · next same' => exact ⟨same_tree same', same_tree same⟩

/-! ## From a list -/

/-- The elements of a Haskell list. -/
def Containers.items {b : Type} : GHC.Types.«[]» b → List b
  | .«[]» => []
  | .«:» x rest => x :: items rest

/-- A left fold that has a result for each step. `Keep` is true for each state,
and `view` gives the meaning of a state. -/
theorem Containers.fold_builds {b c d : Type} {f : b → Option (c → Option b)} {view : b → d} {step : d → c → d} {Keep : Nat → b → Prop}
    (next : ∀ n state x, Keep (n + 1) state → ∃ state', ((f state).bind fun g => g x) = some state' ∧ Keep n state' ∧
      view state' = step (view state) x) (list : GHC.Types.«[]» c) (state : b) (keep : Keep (items list).length state) :
    ∃ state', GHC.Internal.Foldable.«listFoldlEvaluated.loop» b c f state list = some state' ∧ Keep 0 state' ∧
      view state' = (items list).foldl step (view state) := by
  induction list generalizing state with
  | «[]» => rw [GHC.Internal.Foldable.«listFoldlEvaluated.loop».eq_def]; exact ⟨state, rfl, keep, rfl⟩
  | «:» x rest ih =>
    obtain ⟨state', eq, keep', same⟩ := next _ state x keep
    obtain ⟨last, eq', keep'', same'⟩ := ih state' keep'
    rw [GHC.Internal.Foldable.«listFoldlEvaluated.loop».eq_def]
    exact ⟨last, by simp only [eq, Option.bind_some, eq'], keep'', by rw [same', same]; rfl⟩

/-- The elements of the state of `fromList`. -/
def builderList : SetBuilder a → List a
  | .BAsc stack => stack.toList
  | .BSet t => t.toList

/-- A correct state of `fromList`, with space for `more` elements. -/
def BuilderValid (cmp : a → a → _root_.Ordering) (more : Nat) (builder : SetBuilder a) : Prop :=
  Sorted cmp (builderList builder) ∧ (builderList builder).length + more + 1 < limit ∧
    match builder with
    | .BAsc stack => stack.Rising 0
    | .BSet t => t.Valid

theorem insertB_builds (orders : Orders dOrd cmp) {builder : SetBuilder a} (valid : BuilderValid cmp (more + 1) builder) :
    ∃ builder', insertB a dOrd x builder = some builder' ∧ BuilderValid cmp more builder' ∧
      builderList builder' = insertion cmp x (builderList builder) := by
  obtain ⟨sorted, small, shape⟩ := valid
  have length := (sorted.length_insertion x).2
  suffices ∃ builder', insertB a dOrd x builder = some builder' ∧ builderList builder' = insertion cmp x (builderList builder) ∧
      match builder' with
      | .BAsc stack => stack.Rising 0
      | .BSet t => t.Valid by
    obtain ⟨builder', eq, elements, shape'⟩ := this
    exact ⟨builder', eq, ⟨by rw [elements]; exact sorted.insertion, by rw [elements]; omega, shape'⟩, elements⟩
  cases builder with
  | BSet t =>
    simp only [insertB, builderList] at *
    take insert_builds (x := x) (unused := x) orders shape sorted (by rw [← Set.length_toList]; omega) with v valid elements count
    exact ⟨_, rfl, elements, valid⟩
  | BAsc stack =>
    cases stack with
    | Nada => exact ⟨_, rfl, rfl, trivial, ⟨0, rfl⟩, Nat.zero_le _, trivial⟩
    | Push y l rest =>
      have rising := shape
      obtain ⟨validL, completeL, _, higher⟩ := shape
      have split : (Stack.Push y l rest).toList = (rest.toList ++ l.toList) ++ y :: [] := by simp [Stack.toList]
      simp only [builderList] at sorted small ⊢
      rw [split] at sorted ⊢
      obtain ⟨_, _, left, right⟩ := Containers.sorted_node.mp sorted
      simp only [insertB, orders x y, Option.bind_some]
      cases order : cmp x y <;> simp only [ordering]
      · take ascLinkAll_builds rising (by omega) with t valid elements count
        take insert_builds (x := x) (unused := x) orders valid (by rw [elements, split]; exact sorted) (by rw [count]; omega)
          with v valid' elements' count'
        exact ⟨_, rfl, by rw [← split, ← elements]; exact elements', valid'⟩
      · exact ⟨_, rfl, by rw [insertion_eq left right order]; simp [«$WPush», «$WBAsc», Stack.toList], validL, completeL, Nat.zero_le _, higher⟩
      · rw [insertion_gt left right order]
        cases l with
        | Tip =>
          have := ascLinkTop_builds (t := .Bin (int 1) y .Tip .Tip) (x := x) (stack := rest)
            ⟨rfl, .inl (by simp [Set.count]), trivial, trivial⟩ ⟨1, rfl⟩ (by simp [Set.count]) higher
            (by simp only [split, List.length_append, List.length_singleton, Set.count] at *; omega)
          obtain ⟨s, eq, rising', elements⟩ := this
          refine ⟨.BAsc s, ?_, ?_, rising'⟩
          · show Option.bind (ascLinkTop a rest (.«I#» (int 1)) (.Bin (int 1) y .Tip .Tip) x) _ = _
            rw [show (Set.Bin (int 1) y (.Tip : Set a) .Tip).count = 1 from rfl] at eq
            rw [eq]; rfl
          · simpa [builderList, Set.toList] using elements
        | Bin s z ll lr =>
          exact ⟨_, rfl, by simp [«$WPush», «$WBAsc», Stack.toList, Set.toList], trivial, ⟨0, rfl⟩, Nat.zero_le _,
            validL, completeL, by simp [Set.count], higher⟩

/-- `fromList` puts the elements in the set from the first to the last. -/
theorem fromList_builds (orders : Orders dOrd cmp) {list : GHC.Types.«[]» a} (small : (items list).length + 1 < limit) :
    Builds (fromList a dOrd list) ((items list).foldl (fun xs x => insertion cmp x xs) []) := by
  obtain ⟨last, eq, ⟨_, small', shape⟩, elements⟩ := fold_builds (view := builderList) (Keep := BuilderValid cmp)
    (f := fun a4 => some fun a5 => GHC.Internal.Base.flip a (SetBuilder a) (SetBuilder a)
      (fun a2 => some fun a3 => insertB a dOrd a2 a3) a4 a5)
    (step := fun xs x => insertion cmp x xs) (fun n state x keep => insertB_builds orders keep) list
    (.BAsc .Nada) ⟨sorted_nil, by simp only [builderList, Stack.toList, List.length_nil]; omega, trivial⟩
  simp only [fromList, «$WBAsc», eq, Option.bind_some]
  cases last with
  | BSet t => exact ⟨t, rfl, shape, elements⟩
  | BAsc stack =>
    have := ascLinkAll_builds shape (by simp only [builderList] at small'; omega)
    rwa [show stack.toList = _ from elements] at this
end Fc
