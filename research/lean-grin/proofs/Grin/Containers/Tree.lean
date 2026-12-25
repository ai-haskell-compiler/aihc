import Fc.Data.Set.Internal

/-!
# The search trees of `Data.Set`

These theorems are about the generated code of `Data.Set.Internal`. Each one
says that a function that builds a tree has a result, that the result is a
valid tree, and which elements it has. A valid tree has correct size fields, and
each node is in balance. The balance is necessary: `balanceL` stops with an error
for some trees that are not in balance, and drops elements for others.

A size field has 64 bits. The theorems are for trees with less than `limit`
elements, thus no calculation overflows.
-/

namespace Fc
open Data.Set.Internal GHC.Types GHC.Internal.Classes GHC.Prim.Num Utils.Containers.Internal.Strict

/-! ## Operations on `Int` -/

namespace Containers

@[simp] theorem int_add (x y : Primop.«Int#») : «$fNumInt$c+» (.«I#» x) (.«I#» y) = .«I#» (x + y) := rfl
@[simp] theorem int_mul (x y : Primop.«Int#») : «$fNumInt$c*» (.«I#» x) (.«I#» y) = .«I#» (x * y) := rfl

theorem isTrue_truth (p : Prop) [Decidable p] : «isTrue#» (Primop.truth p) = if p then .True else .False := by
  by_cases h : p <;> simp [«isTrue#», Primop.truth, h]

@[simp] theorem int_lt (x y : Primop.«Int#») : «$fOrdInt$c<» (.«I#» x) (.«I#» y) = if x < y then .True else .False :=
  isTrue_truth _
@[simp] theorem int_gt (x y : Primop.«Int#») : «$fOrdInt$c>» (.«I#» x) (.«I#» y) = if y < x then .True else .False :=
  isTrue_truth _
@[simp] theorem int_le (x y : Primop.«Int#») : «$fOrdInt$c<=» (.«I#» x) (.«I#» y) = if x ≤ y then .True else .False :=
  isTrue_truth _
@[simp] theorem int_eq (x y : Primop.«Int#») : «$fEqInt$c==» (.«I#» x) (.«I#» y) = if x = y then .True else .False := by
  by_cases h : x = y <;> simp [«$fEqInt$c==», Primop.«==#», Primop.truth, h]

theorem test_true (p : Prop) [Decidable p] : ((if p then .True else .False) = Bool.True) ↔ p := by
  by_cases h : p <;> simp [h]
theorem test_false (p : Prop) [Decidable p] : ((if p then .True else .False) = Bool.False) ↔ ¬p := by
  by_cases h : p <;> simp [h]

/-- The size field of a tree with `count` elements. -/
def int (count : Nat) : Primop.«Int#» := Int64.ofNat count

/-- A number of elements that a size field can hold, with space for the products
in the tests of the balance. -/
def limit : Nat := 2 ^ 60

theorem int_toInt (h : n < 2 ^ 63) : (int n).toInt = n := by
  simp only [int]; exact Int64.toInt_ofNat_of_lt h

theorem int_lt_int (hx : x < 2 ^ 63) (hy : y < 2 ^ 63) : int x < int y ↔ x < y := by
  rw [Int64.lt_iff_toInt_lt, int_toInt hx, int_toInt hy]; omega
theorem int_le_int (hx : x < 2 ^ 63) (hy : y < 2 ^ 63) : int x ≤ int y ↔ x ≤ y := by
  rw [Int64.le_iff_toInt_le, int_toInt hx, int_toInt hy]; omega
theorem int_inj (hx : x < 2 ^ 63) (hy : y < 2 ^ 63) : int x = int y ↔ x = y := by
  rw [← Int64.toInt_inj, int_toInt hx, int_toInt hy]; omega
theorem int_plus : int x + int y = int (x + y) := by simp [int]
theorem int_times : int x * int y = int (x * y) := by simp [int]
theorem int_zero : (0 : Primop.«Int#») = int 0 := rfl
theorem int_one : (1 : Primop.«Int#») = int 1 := rfl
theorem int_two : (2 : Primop.«Int#») = int 2 := rfl
theorem int_three : (3 : Primop.«Int#») = int 3 := rfl
end Containers
open Containers

/-! ## Trees -/

namespace Data.Set.Internal.Set
variable {a : Type}

/-- The elements from left to right. -/
def toList : Set a → List a
  | Tip => []
  | Bin _ x l r => l.toList ++ x :: r.toList

/-- The number of elements. -/
def count : Set a → Nat
  | Tip => 0
  | Bin _ _ l r => l.count + r.count + 1

theorem length_toList : (t : Set a) → t.toList.length = t.count
  | Tip => rfl
  | Bin _ _ l r => by simp [toList, count, length_toList l, length_toList r]; omega

theorem toList_nil {t : Set a} (h : t.count = 0) : t.toList = [] :=
  List.eq_nil_of_length_eq_zero (h ▸ length_toList t)

/-- Two trees can be the children of one node. -/
def Balanced (l r : Nat) : Prop := l + r ≤ 1 ∨ (l ≤ 3 * r ∧ r ≤ 3 * l)

/-- Each size field is correct. -/
def Sized : Set a → Prop
  | Tip => True
  | Bin size _ l r => size = int (l.count + r.count + 1) ∧ l.Sized ∧ r.Sized

/-- Each size field is correct, and each node is in balance. -/
def Valid : Set a → Prop
  | Tip => True
  | Bin size _ l r => size = int (l.count + r.count + 1) ∧ Balanced l.count r.count ∧ l.Valid ∧ r.Valid

theorem Valid.sized : {t : Set a} → t.Valid → t.Sized
  | Tip, _ => trivial
  | Bin _ _ _ _, ⟨size, _, l, r⟩ => ⟨size, l.sized, r.sized⟩

end Data.Set.Internal.Set
open Data.Set.Internal

theorem size_of (h : t.Sized) : size a t = .«I#» (int t.count) := by
  cases t with
  | Tip => rfl
  | Bin s x l r => exact congrArg _ h.1

/-- One side of a tree is a little too large, because one operation changed it. -/
def Heavy (large small : Nat) : Prop :=
  (small = 0 ∧ large ≤ 3 ∨ 1 ≤ small ∧ 2 * large ≤ 9 * small + 4) ∧ (small ≤ 3 * large ∨ large + small ≤ 1)

/-- Calculate the operations on `Int` in a hypothesis or in the goal. -/
macro "calculate" place:(Lean.Parser.Tactic.location)? : tactic => `(tactic|
  simp only [int_lt, int_gt, int_le, int_eq, int_add, int_mul, delta, ratio, size, «$WBin»] $[$place]?)

/-- Write each number in a tree as `int count`. -/
macro "counts" : tactic => `(tactic|
  simp only [int_one, int_two, int_three, int_zero, int_plus, int_times])

theorem size_eq (h : t.Valid) : size a t = .«I#» (int t.count) := size_of h.sized

/-- The operation gives a valid tree with these elements. -/
def Builds (result : Option (Set a)) (elements : List a) : Prop :=
  ∃ t, result = some t ∧ t.Valid ∧ t.toList = elements

/-- Do the tests in a rebalance function, and compare the sizes of the result. -/
macro "rebalance" : tactic => `(tactic| (
  try simp only [Heavy, limit, Set.count, Set.Balanced] at *
  try simp only [size_eq, *]
  try calculate
  try counts
  try simp (disch := omega) only [int_lt_int, int_le_int, int_inj]
  (repeat' split) <;> (try simp only [test_true, test_false] at *) <;> first
    | (exfalso; omega)
    | (refine ⟨_, rfl, ?_, ?_⟩
       · simp only [Set.Valid, Set.count, Set.Balanced, *, and_true, true_and]
         repeat' apply And.intro
         all_goals first | omega | (congr 1; omega) | rfl
       · simp (disch := omega) [Set.toList, Set.toList_nil])))

/-- Take the sizes out of a valid tree with two levels. -/
macro "open_tree " valid:ident : tactic => `(tactic| first
  | obtain ⟨_, _, ⟨_, _, _, _⟩, ⟨_, _, _, _⟩⟩ := $valid
  | obtain ⟨_, _, ⟨_, _, _, _⟩, _⟩ := $valid
  | obtain ⟨_, _, _, ⟨_, _, _, _⟩⟩ := $valid
  | obtain ⟨_, _, _, _⟩ := $valid
  | skip)

theorem balanceL_builds (hl : l.Valid) (hr : r.Valid) (heavy : Heavy l.count r.count)
    (small : l.count + r.count < limit) : Builds (balanceL a x l r) (l.toList ++ x :: r.toList) := by
  rcases l with ⟨_, _, _ | _, _ | _⟩ | _ <;> open_tree hl <;> rcases r with _ | _ <;> open_tree hr <;>
    simp only [balanceL, balanceL_] <;> rebalance

theorem balanceR_builds (hl : l.Valid) (hr : r.Valid) (heavy : Heavy r.count l.count)
    (small : l.count + r.count < limit) : Builds (balanceR a x l r) (l.toList ++ x :: r.toList) := by
  rcases r with ⟨_, _, _ | _, _ | _⟩ | _ <;> open_tree hr <;> rcases l with _ | _ <;> open_tree hl <;>
    simp only [balanceR, balanceR_] <;> rebalance

/-! ## Joining trees -/

theorem count_of {t : Set a} (h : t.toList = xs) : t.count = xs.length := by rw [← Set.length_toList, h]

/-- Use the result of a recursive call: name the tree, and count its elements. -/
macro "take " call:term " with " tree:ident valid:ident elements:ident count:ident : tactic => `(tactic| (
  refine Exists.elim $call ?_
  intro $tree:ident result
  have $valid:ident := result.2.1
  have $elements:ident := result.2.2
  have $count:ident := count_of result.2.2
  try simp only [List.length_append, List.length_cons, List.length_nil, Set.length_toList] at $count:ident
  simp only [result.1, Option.bind_some]
  clear result))

theorem bin_builds {l r : Set a} {size : Primop.«Int#»} (hl : l.Valid) (hr : r.Valid) (balance : Set.Balanced l.count r.count)
    (h : size = int (l.count + r.count + 1)) : Builds (some (.Bin size x l r)) (l.toList ++ x :: r.toList) :=
  ⟨_, rfl, ⟨h, balance, hl, hr⟩, rfl⟩

theorem singleton_builds (x : a) : Builds (some (Data.Set.Internal.singleton a x)) [x] :=
  bin_builds (l := .Tip) (r := .Tip) trivial trivial (.inl (by simp [Set.count])) rfl

theorem insertMax_builds (h : t.Valid) (small : t.count + 1 < limit) : Builds (insertMax a x t) (t.toList ++ [x]) := by
  induction t with
  | Tip => rw [insertMax.eq_def]; exact singleton_builds x
  | Bin s y l r _ ih =>
    obtain ⟨size, balance, hl, hr⟩ := h
    simp only [Set.count, Set.Balanced] at small balance
    rw [insertMax.eq_def]; dsimp only
    take ih hr (by omega) with r' valid elements count
    have := balanceR_builds (x := y) hl valid (by simp only [Heavy]; omega) (by omega)
    simpa [elements, Set.toList] using this

theorem insertMin_builds (h : t.Valid) (small : t.count + 1 < limit) : Builds (insertMin a x t) (x :: t.toList) := by
  induction t with
  | Tip => rw [insertMin.eq_def]; exact singleton_builds x
  | Bin s y l r ih _ =>
    obtain ⟨size, balance, hl, hr⟩ := h
    simp only [Set.count, Set.Balanced] at small balance
    rw [insertMin.eq_def]; dsimp only
    take ih hl (by omega) with l' valid elements count
    have := balanceL_builds (x := y) valid hr (by simp only [Heavy]; omega) (by omega)
    simpa [elements, Set.toList] using this

theorem linkL__builds (hl : l.Valid) (hr : r.Valid) (some : 1 ≤ r.count)
    (balance : r.count ≤ 3 * l.count ∨ l.count + r.count ≤ 1) (small : l.count + r.count + 1 < limit) :
    Builds (linkL_ a x l (.«I#» (int r.count)) r) (l.toList ++ x :: r.toList) := by
  induction l with
  | Tip =>
    simp only [Set.count] at balance
    rw [linkL_.eq_def]
    exact bin_builds (l := .Tip) (size := int 1 + int r.count) trivial hr (.inl (by simp only [Set.count]; omega)) (by
      simp only [int_plus, Set.count]; congr 1; omega)
  | Bin s y ll lr _ ih =>
    have valid := hl
    obtain ⟨size, inner, hll, hlr⟩ := hl
    simp only [Set.count, Set.Balanced, limit] at small balance inner
    rw [linkL_.eq_def]; dsimp only
    subst size
    calculate; counts
    simp (disch := omega) only [int_lt_int]
    split <;> simp only [test_true, test_false] at *
    · take ih hlr (by omega) (by simp only [limit]; omega) with v valid elements count
      have := balanceR_builds (x := y) hll valid (by simp only [Heavy]; omega) (by simp only [limit]; omega)
      simpa [elements, Set.toList] using this
    · exact bin_builds valid hr (by simp only [Set.Balanced, Set.count]; omega) (by
        simp only [Set.count]; congr 1; omega)

theorem linkR__builds (hl : l.Valid) (hr : r.Valid) (some : 1 ≤ l.count)
    (balance : l.count ≤ 3 * r.count ∨ l.count + r.count ≤ 1) (small : l.count + r.count + 1 < limit) :
    Builds (linkR_ a x (.«I#» (int l.count)) l r) (l.toList ++ x :: r.toList) := by
  induction r with
  | Tip =>
    simp only [Set.count] at balance
    rw [linkR_.eq_def]
    exact bin_builds (r := .Tip) (size := int 1 + int l.count) hl trivial (.inl (by simp only [Set.count]; omega)) (by
      simp only [int_plus, Set.count]; congr 1; omega)
  | Bin s y rl rr ih _ =>
    have valid := hr
    obtain ⟨size, inner, hrl, hrr⟩ := hr
    simp only [Set.count, Set.Balanced, limit] at small balance inner
    rw [linkR_.eq_def]; dsimp only
    subst size
    calculate; counts
    simp (disch := omega) only [int_lt_int]
    split <;> simp only [test_true, test_false] at *
    · take ih hrl (by omega) (by simp only [limit]; omega) with v valid elements count
      have := balanceL_builds (x := y) valid hrr (by simp only [Heavy]; omega) (by simp only [limit]; omega)
      simpa [elements, Set.toList] using this
    · exact bin_builds hl valid (by simp only [Set.Balanced, Set.count]; omega) (by
        simp only [Set.count]; congr 1; omega)

theorem linkL_builds (hl : l.Valid) (hr : r.Valid) (balance : r.count ≤ 3 * l.count ∨ l.count + r.count ≤ 1)
    (small : l.count + r.count + 1 < limit) : Builds (linkL a x l r) (l.toList ++ x :: r.toList) := by
  cases r with
  | Tip => exact insertMax_builds hl small
  | Bin s y rl rr =>
    have := linkL__builds (x := x) hl hr (by simp [Set.count]) balance small
    rwa [Set.count, ← hr.1] at this

theorem linkR_builds (hl : l.Valid) (hr : r.Valid) (balance : l.count ≤ 3 * r.count ∨ l.count + r.count ≤ 1)
    (small : l.count + r.count + 1 < limit) : Builds (linkR a x l r) (l.toList ++ x :: r.toList) := by
  cases l with
  | Tip => exact insertMin_builds hr (by simp only [Set.count] at small; omega)
  | Bin s y ll lr =>
    have := linkR__builds (x := x) hl hr (by simp [Set.count]) balance small
    rwa [Set.count, ← hl.1] at this

/-- `link` joins two trees of all sizes, with an element between them. -/
theorem link_builds (hl : l.Valid) (hr : r.Valid) (small : l.count + r.count + 1 < limit) :
    Builds (link a x l r) (l.toList ++ x :: r.toList) := by
  cases l with
  | Tip => exact insertMin_builds hr (by simp only [Set.count] at small; omega)
  | Bin ls y ll lr =>
    cases r with
    | Tip => exact insertMax_builds hl small
    | Bin rs z rl rr =>
      have validL := hl
      have validR := hr
      obtain ⟨sizeL, balanceL, hll, hlr⟩ := hl
      obtain ⟨sizeR, balanceR, hrl, hrr⟩ := hr
      simp only [Set.count, Set.Balanced, limit] at small balanceL balanceR
      simp only [link]
      have right := linkR__builds (x := x) validL hrl (by simp [Set.count])
      have left := linkL__builds (x := x) hlr validR (by simp [Set.count])
      simp only [Set.count, ← sizeL, ← sizeR, limit] at right left
      calculate
      simp only [sizeL, sizeR] at *
      counts
      simp (disch := omega) only [int_lt_int]
      split <;> simp only [test_true, test_false] at *
      · take right (by omega) (by omega) with v valid elements count
        have := balanceL_builds (x := z) valid hrr (by simp only [Set.count, Heavy] at *; omega)
          (by simp only [Set.count, limit] at *; omega)
        simpa [elements, Set.toList] using this
      · split <;> simp only [test_true, test_false] at *
        · take left (by omega) (by omega) with v valid elements count
          have := balanceR_builds (x := y) hll valid (by simp only [Set.count, Heavy] at *; omega)
            (by simp only [Set.count, limit] at *; omega)
          simpa [elements, Set.toList] using this
        · exact bin_builds validL validR (by simp only [Set.Balanced, Set.count]; omega) (by
            simp only [Set.count]; congr 1; omega)

theorem maxView_builds (hl : l.Valid) (hr : r.Valid) (balance : Set.Balanced l.count r.count)
    (small : l.count + r.count < limit) : ∃ last rest, «maxViewSure.go» a x l r = some (.«:*:» last rest) ∧
      rest.Valid ∧ rest.toList ++ [last] = l.toList ++ x :: r.toList := by
  induction r generalizing x l with
  | Tip => exact ⟨x, l, by rw [«maxViewSure.go».eq_def]; rfl, hl, rfl⟩
  | Bin s y rl rr _ ih =>
    obtain ⟨size, inner, hrl, hrr⟩ := hr
    simp only [Set.count, Set.Balanced, limit] at small balance
    obtain ⟨last, rest, eq, valid, elements⟩ := ih (x := y) hrl hrr inner (by simp only [limit]; omega)
    have count := congrArg List.length elements
    simp only [List.length_append, List.length_cons, List.length_nil, Set.length_toList] at count
    rw [«maxViewSure.go».eq_def]
    simp only [eq, Option.bind_some]
    take balanceL_builds (x := x) hl valid (by simp only [Heavy]; omega) (by simp only [limit]; omega)
      with v valid' elements' count'
    exact ⟨last, v, rfl, valid', by simp [elements', Set.toList, elements]⟩

theorem minView_builds (hl : l.Valid) (hr : r.Valid) (balance : Set.Balanced l.count r.count)
    (small : l.count + r.count < limit) : ∃ first rest, «minViewSure.go» a x l r = some (.«:*:» first rest) ∧
      rest.Valid ∧ first :: rest.toList = l.toList ++ x :: r.toList := by
  induction l generalizing x r with
  | Tip => exact ⟨x, r, by rw [«minViewSure.go».eq_def]; rfl, hr, rfl⟩
  | Bin s y ll lr ih _ =>
    obtain ⟨size, inner, hll, hlr⟩ := hl
    simp only [Set.count, Set.Balanced, limit] at small balance
    obtain ⟨first, rest, eq, valid, elements⟩ := ih (x := y) hll hlr inner (by simp only [limit]; omega)
    have count := congrArg List.length elements
    simp only [List.length_append, List.length_cons, Set.length_toList] at count
    rw [«minViewSure.go».eq_def]
    simp only [eq, Option.bind_some]
    take balanceR_builds (x := x) valid hr (by simp only [Heavy]; omega) (by simp only [limit]; omega)
      with v valid' elements' count'
    exact ⟨first, v, rfl, valid', by rw [elements', ← List.cons_append, elements]; rfl⟩

/-- `glue` joins two trees that are in balance. -/
theorem glue_builds (hl : l.Valid) (hr : r.Valid) (balance : Set.Balanced l.count r.count)
    (small : l.count + r.count < limit) : Builds (glue a l r) (l.toList ++ r.toList) := by
  cases l with
  | Tip => exact ⟨r, rfl, hr, rfl⟩
  | Bin ls y ll lr =>
    cases r with
    | Tip => exact ⟨_, rfl, hl, by simp [Set.toList]⟩
    | Bin rs z rl rr =>
      have validL := hl
      have validR := hr
      obtain ⟨sizeL, balanceL, hll, hlr⟩ := hl
      obtain ⟨sizeR, balanceR, hrl, hrr⟩ := hr
      simp only [Set.count, limit] at small balance
      simp only [glue]
      calculate
      simp only [sizeL, sizeR]
      counts
      simp (disch := omega) only [int_lt_int]
      split <;> simp only [test_true, test_false] at *
      · obtain ⟨last, rest, eq, valid, elements⟩ := maxView_builds (x := y) hll hlr balanceL (by simp only [limit]; omega)
        have count := congrArg List.length elements
        simp only [List.length_append, List.length_cons, List.length_nil, Set.length_toList] at count
        simp only [eq, Option.bind_some, ← sizeR]
        have := bin_builds (x := last) (size := int (ll.count + lr.count + 1 + (rl.count + rr.count + 1))) valid validR
          (by simp only [Set.Balanced, Set.count] at *; omega) (by simp only [Set.count]; congr 1; omega)
        simp only [Set.toList, ← elements] at this ⊢
        simpa using this
      · obtain ⟨first, rest, eq, valid, elements⟩ := minView_builds (x := z) hrl hrr balanceR (by simp only [limit]; omega)
        have count := congrArg List.length elements
        simp only [List.length_append, List.length_cons, Set.length_toList] at count
        simp only [eq, Option.bind_some, ← sizeL]
        have := bin_builds (x := first) (size := int (ll.count + lr.count + 1 + (rl.count + rr.count + 1))) validL valid
          (by simp only [Set.Balanced, Set.count] at *; omega) (by simp only [Set.count]; congr 1; omega)
        simp only [Set.toList, ← elements] at this ⊢
        simpa using this

theorem link2L__builds (hl : l.Valid) (hr : r.Valid) (some : 1 ≤ r.count)
    (balance : r.count ≤ 3 * l.count ∨ l.count + r.count ≤ 1) (small : l.count + r.count < limit) :
    Builds (link2L_ a l (.«I#» (int r.count)) r) (l.toList ++ r.toList) := by
  induction l with
  | Tip => exact ⟨r, by rw [link2L_.eq_def], hr, rfl⟩
  | Bin s y ll lr _ ih =>
    have valid := hl
    obtain ⟨size, inner, hll, hlr⟩ := hl
    simp only [Set.count, Set.Balanced, limit] at small balance inner
    rw [link2L_.eq_def]; dsimp only
    subst size
    calculate; counts
    simp (disch := omega) only [int_lt_int]
    split <;> simp only [test_true, test_false] at *
    · take ih hlr (by omega) (by simp only [limit]; omega) with v valid elements count
      have := balanceR_builds (x := y) hll valid (by simp only [Heavy]; omega) (by simp only [limit]; omega)
      simpa [elements, Set.toList] using this
    · exact glue_builds valid hr (by simp only [Set.Balanced, Set.count]; omega) (by simp only [Set.count, limit]; omega)

theorem link2R__builds (hl : l.Valid) (hr : r.Valid) (some : 1 ≤ l.count)
    (balance : l.count ≤ 3 * r.count ∨ l.count + r.count ≤ 1) (small : l.count + r.count < limit) :
    Builds (link2R_ a (.«I#» (int l.count)) l r) (l.toList ++ r.toList) := by
  induction r with
  | Tip => exact ⟨l, by rw [link2R_.eq_def], hl, by simp [Set.toList]⟩
  | Bin s y rl rr ih _ =>
    have valid := hr
    obtain ⟨size, inner, hrl, hrr⟩ := hr
    simp only [Set.count, Set.Balanced, limit] at small balance inner
    rw [link2R_.eq_def]; dsimp only
    subst size
    calculate; counts
    simp (disch := omega) only [int_lt_int]
    split <;> simp only [test_true, test_false] at *
    · take ih hrl (by omega) (by simp only [limit]; omega) with v valid elements count
      have := balanceL_builds (x := y) valid hrr (by simp only [Heavy]; omega) (by simp only [limit]; omega)
      simpa [elements, Set.toList] using this
    · exact glue_builds hl valid (by simp only [Set.Balanced, Set.count]; omega) (by simp only [Set.count, limit]; omega)

/-- `link2` joins two trees of all sizes. -/
theorem link2_builds (hl : l.Valid) (hr : r.Valid) (small : l.count + r.count < limit) :
    Builds (link2 a l r) (l.toList ++ r.toList) := by
  cases l with
  | Tip => exact ⟨r, rfl, hr, rfl⟩
  | Bin ls y ll lr =>
    cases r with
    | Tip => exact ⟨_, rfl, hl, by simp [Set.toList]⟩
    | Bin rs z rl rr =>
      have validL := hl
      have validR := hr
      obtain ⟨sizeL, balanceL, hll, hlr⟩ := hl
      obtain ⟨sizeR, balanceR, hrl, hrr⟩ := hr
      simp only [Set.count, Set.Balanced, limit] at small balanceL balanceR
      simp only [link2]
      have right := link2R__builds validL hrl (by simp [Set.count])
      have left := link2L__builds hlr validR (by simp [Set.count])
      simp only [Set.count, ← sizeL, ← sizeR, limit] at right left
      calculate
      simp only [sizeL, sizeR] at *
      counts
      simp (disch := omega) only [int_lt_int]
      split <;> simp only [test_true, test_false] at *
      · take right (by omega) (by omega) with v valid elements count
        have := balanceL_builds (x := z) valid hrr (by simp only [Set.count, Heavy] at *; omega)
          (by simp only [Set.count, limit] at *; omega)
        simpa [elements, Set.toList] using this
      · split <;> simp only [test_true, test_false] at *
        · take left (by omega) (by omega) with v valid elements count
          have := balanceR_builds (x := y) hll valid (by simp only [Set.count, Heavy] at *; omega)
            (by simp only [Set.count, limit] at *; omega)
          simpa [elements, Set.toList] using this
        · exact glue_builds validL validR (by simp only [Set.Balanced, Set.count]; omega) (by
            simp only [Set.count, limit]; omega)
end Fc
