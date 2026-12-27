import Fc.Aihc.Grin.Simplify
import Grin.Containers.Facts

/-!
# Facts about the library functions

The translated list functions give the same results as the list functions of
Lean. A translated function can have no result, so each theorem also says that
the function has one. The premise is that the argument function has a result for
each element of the list.
-/

namespace Fc
open Containers GHC.Internal

/-- One step of a computation with a partial result. -/
theorem bind_eq {a b : Type} {result : Option a} {x : a} {answer : Option b} {next : a → Option b} (h : result = some x)
    (h' : next x = answer) :
    result.bind next = answer := by rw [h, Option.bind_some, h']

/-! ## Lists -/

/-- The Haskell list with these elements. -/
def Containers.haskell {a : Type} : List a → GHC.Types.«[]» a
  | [] => .«[]»
  | x :: xs => .«:» x (haskell xs)

variable {a b c : Type}

@[simp] theorem items_haskell (list : List a) : items (haskell list) = list := by
  induction list with
  | nil => rfl
  | cons x xs ih => simp [haskell, items, ih]

@[simp] theorem haskell_items (list : GHC.Types.«[]» a) : haskell (items list) = list := by
  induction list with
  | «[]» => rfl
  | «:» x xs ih => simp [haskell, items, ih]

theorem items_injective {xs ys : GHC.Types.«[]» a} (h : items xs = items ys) : xs = ys := by
  rw [← haskell_items xs, h, haskell_items]

theorem map_eq {f : a → Option b} {g : a → b} {list : GHC.Types.«[]» a} (h : ∀ x ∈ items list, f x = some (g x)) :
    Base.map a b f list = some (haskell ((items list).map g)) := by
  induction list with
  | «[]» => rw [Base.map.eq_def]; rfl
  | «:» x rest ih =>
    simp only [items, List.mem_cons, forall_eq_or_imp] at h
    rw [Base.map.eq_def]
    simp only [h.1, Option.bind_some, ih h.2]
    rfl

theorem foldr_eq {f : a → Option (b → Option b)} {g : a → b → b} {start : b} {list : GHC.Types.«[]» a}
    (h : ∀ x ∈ items list, ∀ y, (f x).bind (fun k => k y) = some (g x y)) :
    Base.«foldr.go» a b f start list = some ((items list).foldr g start) := by
  induction list with
  | «[]» => rw [Base.«foldr.go».eq_def]; rfl
  | «:» x rest ih =>
    simp only [items, List.mem_cons, forall_eq_or_imp] at h
    rw [Base.«foldr.go».eq_def]
    simp only [ih h.2, Option.bind_some, h.1]
    rfl

theorem boolean_or (x y : Bool) : GHC.Classes.«||» (boolean x) (boolean y) = boolean (x || y) := by
  cases x <;> cases y <;> rfl
theorem boolean_and (x y : Bool) : GHC.Classes.«&&» (boolean x) (boolean y) = boolean (x && y) := by
  cases x <;> cases y <;> rfl
theorem boolean_not (x : Bool) : GHC.Classes.not (boolean x) = boolean (!x) := by cases x <;> rfl

@[simp] theorem boolean_true : boolean x = .True ↔ x = true := by cases x <;> simp [boolean]
@[simp] theorem boolean_false : boolean x = .False ↔ x = false := by cases x <;> simp [boolean]

/-- `any p list`. -/
theorem any_eq {p : a → Option GHC.Types.Bool} {q : a → Bool} {list : GHC.Types.«[]» a} (h : ∀ x ∈ items list, p x = some (boolean (q x))) :
    ((GHC.Internal.Data.Foldable.any GHC.Types.«[]» a Foldable.«$fFoldable[]» p).bind fun f => f list) = some (boolean ((items list).any q)) := by
  have step := foldr_eq (list := list) (start := GHC.Types.Bool.False) (g := fun x y => GHC.Classes.«||» (boolean (q x)) y)
    (f := fun value => some fun result => (p value).bind fun v => some (GHC.Classes.«||» v result))
    (fun x member y => by simp [h x member])
  refine step.trans (congrArg some ?_)
  clear step h
  induction items list with
  | nil => rfl
  | cons x xs ih => rw [List.foldr_cons, ih, boolean_or, List.any_cons]

/-- `all p list`. -/
theorem all_eq {p : a → Option GHC.Types.Bool} {q : a → Bool} {list : GHC.Types.«[]» a} (h : ∀ x ∈ items list, p x = some (boolean (q x))) :
    ((GHC.Internal.Data.Foldable.all GHC.Types.«[]» a Foldable.«$fFoldable[]» p).bind fun f => f list) = some (boolean ((items list).all q)) := by
  have step := foldr_eq (list := list) (start := GHC.Types.Bool.True) (g := fun x y => GHC.Classes.«&&» (boolean (q x)) y)
    (f := fun value => some fun result => (p value).bind fun v => some (GHC.Classes.«&&» v result))
    (fun x member y => by simp [h x member])
  refine step.trans (congrArg some ?_)
  clear step h
  induction items list with
  | nil => rfl
  | cons x xs ih => rw [List.foldr_cons, ih, boolean_and, List.all_cons]

/-- `notElem x list`. -/
theorem notElem_eq {dEq : GHC.Classes.«$Dict$Eq» a} {q : a → Bool} {x : a} {list : GHC.Types.«[]» a}
    (h : ∀ y ∈ items list, ((GHC.Classes.«==» a dEq) y).bind (fun f => f x) = some (boolean (q y))) :
    GHC.Internal.Data.Foldable.notElem GHC.Types.«[]» a Foldable.«$fFoldable[]» dEq x list = some (boolean (!(items list).any q)) := by
  have step := foldr_eq (list := list) (start := GHC.Types.Bool.False) (g := fun x y => GHC.Classes.«||» (boolean (q x)) y)
    (f := fun value => some fun rest => (((GHC.Classes.«==» a dEq) value).bind fun f => f x).bind fun v => some (GHC.Classes.«||» v rest))
    (fun x member y => by simp only [Option.bind_some, h x member])
  have total : (items list).foldr (fun x y => GHC.Classes.«||» (boolean (q x)) y) GHC.Types.Bool.False = boolean ((items list).any q) := by
    clear step h
    induction items list with
    | nil => rfl
    | cons x xs ih => rw [List.foldr_cons, ih, boolean_or, List.any_cons]
  show (Base.«foldr.go» _ _ _ _ _).bind _ = _
  rw [step, total, ← boolean_not]
  rfl

/-- The code of `find`. -/
theorem find_eq {q : a → Bool} {list : GHC.Types.«[]» a}
    {f : a → Option (GHC.Prim.Base.Maybe a → Option (GHC.Prim.Base.Maybe a))}
    (h : ∀ x ∈ items list, ∀ y, (f x).bind (fun k => k y) = some (if q x then .Just x else y)) :
    Base.«foldr.go» a (GHC.Prim.Base.Maybe a) f .Nothing list = some (maybe ((items list).find? q)) := by
  rw [foldr_eq h]
  clear h
  congr 1
  induction items list with
  | nil => rfl
  | cons x xs ih =>
    rw [List.foldr_cons, ih, List.find?_cons]
    cases q x <;> rfl

theorem zip_eq (left : GHC.Types.«[]» a) (right : GHC.Types.«[]» b) :
    GHC.Internal.List.zip a b left right = some (haskell (List.zipWith .«(,)» (items left) (items right))) := by
  induction left generalizing right with
  | «[]» => rw [GHC.Internal.List.zip.eq_def]; rfl
  | «:» x xs ih =>
    rw [GHC.Internal.List.zip.eq_def]
    cases right with
    | «[]» => rfl
    | «:» y ys => simp only [ih]; rfl

theorem zipWith_eq {f : a → Option (b → Option c)} {g : a → b → c} (h : ∀ x y, (f x).bind (fun k => k y) = some (g x y))
    (left : GHC.Types.«[]» a) (right : GHC.Types.«[]» b) :
    GHC.Internal.List.zipWith a b c f left right = some (haskell (List.zipWith g (items left) (items right))) := by
  induction left generalizing right with
  | «[]» => rw [GHC.Internal.List.zipWith.eq_def]; rfl
  | «:» x xs ih =>
    rw [GHC.Internal.List.zipWith.eq_def]
    cases right with
    | «[]» => rfl
    | «:» y ys => simp only [ih, h]; rfl

theorem append_eq (left right : GHC.Types.«[]» a) : Base.«++» a left right = some (haskell (items left ++ items right)) := by
  induction left with
  | «[]» => rw [Base.«++».eq_def]; simp [items]
  | «:» x xs ih => rw [Base.«++».eq_def]; simp [ih, items, haskell]

theorem length_eq (list : GHC.Types.«[]» a) : Foldable.listLength a list = some (.«I#» (int (items list).length)) := by
  have from_count : ∀ (list : GHC.Types.«[]» a) (count : Nat), Foldable.listLengthFrom a list (int count) = some (int (count + (items list).length)) := by
    intro list
    induction list with
    | «[]» => intro count; rw [Foldable.listLengthFrom.eq_def]; rfl
    | «:» x xs ih =>
      intro count
      rw [Foldable.listLengthFrom.eq_def]
      simp only [Primop.«+#»]
      rw [show int count + 1 = int (count + 1) from int_plus, ih]
      simp only [items, List.length_cons]
      congr 2; omega
  simp only [Foldable.listLength]
  rw [int_zero, from_count, Nat.zero_add]
  rfl

theorem intEq_eq {x y : Primop.«Int#»} : GHC.Internal.Classes.«$fEqInt$c==» (.«I#» x) (.«I#» y) = boolean (x == y) := by
  simp only [GHC.Internal.Classes.«$fEqInt$c==», Primop.«==#», Primop.truth]
  by_cases h : (x == y) = true
  · simp only [h, ite_true]; rfl
  · have h := Bool.eq_false_iff.mpr h; simp only [h]; rfl

/-- The test for equal lengths. It is only correct when the counter of the
length does not start again at zero. -/
theorem length_test {left : GHC.Types.«[]» a} {right : GHC.Types.«[]» b} (hl : (items left).length < limit) (hr : (items right).length < limit) :
    GHC.Internal.Classes.«$fEqInt$c==» (.«I#» (int (items left).length)) (.«I#» (int (items right).length)) =
      boolean (decide ((items left).length = (items right).length)) := by
  rw [intEq_eq]
  simp only [limit] at hl hr
  have same := int_inj (x := (items left).length) (y := (items right).length) (by omega) (by omega)
  congr 1
  rw [Bool.eq_iff_iff, beq_iff_eq, same, decide_eq_true_iff]

/-- A left fold that has a result for each step. `Keep` is true for each state. -/
theorem foldl_keeps {f : b → Option (c → Option b)} {Keep : List c → b → Prop} {list : GHC.Types.«[]» c}
    (next : ∀ before x state, x ∈ items list → Keep before state → ∃ state', ((f state).bind fun g => g x) = some state' ∧ Keep (before ++ [x]) state')
    {state : b} (keep : Keep [] state) :
    ∃ state', Foldable.«listFoldlEvaluated.loop» b c f state list = some state' ∧ Keep (items list) state' := by
  suffices ∀ before, Keep before state → ∃ state', Foldable.«listFoldlEvaluated.loop» b c f state list = some state' ∧
      Keep (before ++ items list) state' from this [] keep
  clear keep
  induction list generalizing state with
  | «[]» => intro before keep; rw [Foldable.«listFoldlEvaluated.loop».eq_def]; exact ⟨state, rfl, by simpa [items] using keep⟩
  | «:» x rest ih =>
    intro before keep
    simp only [items, List.mem_cons] at next
    obtain ⟨state', eq, keep'⟩ := next before x state (.inl rfl) keep
    obtain ⟨last, eq', keep''⟩ := ih (fun before y state member => next before y state (.inr member)) (before ++ [x]) keep'
    rw [Foldable.«listFoldlEvaluated.loop».eq_def]
    exact ⟨last, by simp only [eq, Option.bind_some, eq'], by simpa [items] using keep''⟩

/-! ## The order of lists -/

def listOrder (cmp : a → a → Ordering) (xs ys : GHC.Types.«[]» a) : Ordering := List.compareLex cmp (items xs) (items ys)

instance {cmp : a → a → Ordering} [Std.TransCmp cmp] : Std.TransCmp (listOrder cmp) where
  eq_swap := Std.OrientedCmp.eq_swap (cmp := List.compareLex cmp)
  isLE_trans := Std.TransCmp.isLE_trans (cmp := List.compareLex cmp)

theorem list_orders {dOrd : GHC.Classes.«$Dict$Ord» a} {cmp : a → a → Ordering} (each : Orders dOrd cmp) :
    Orders (GHC.Internal.Classes.«$fOrdList» a dOrd) (listOrder cmp) := by
  intro xs ys
  show GHC.Internal.Classes.compareList a dOrd xs ys = _
  induction xs generalizing ys with
  | «[]» => rw [GHC.Internal.Classes.compareList.eq_def]; cases ys <;> rfl
  | «:» x xs ih =>
    rw [GHC.Internal.Classes.compareList.eq_def]
    cases ys with
    | «[]» => rfl
    | «:» y ys =>
      simp only [each x y, Option.bind_some, listOrder, items, List.compareLex_cons_cons]
      cases cmp x y <;> simp only [ordering, Ordering.then]
      exact ih ys

/-! ## The size of a set

The elements of a set are different. The set is thus not larger than a list with
the names of all its elements. -/

theorem length_le_of_nodup {k : Type} : ∀ {xs names : List k}, xs.Nodup → (∀ x ∈ xs, x ∈ names) → xs.length ≤ names.length
  | [], _, _, _ => Nat.zero_le _
  | x :: xs, names, distinct, inside => by
    obtain ⟨left, right, rfl⟩ := List.append_of_mem (inside x (.head _))
    have distinct := List.nodup_cons.mp distinct
    have := length_le_of_nodup (xs := xs) (names := left ++ right) distinct.2 fun y member => by
      have := inside y (.tail _ member)
      simp only [List.mem_append, List.mem_cons] at this ⊢
      rcases this with h | rfl | h
      · exact .inl h
      · exact absurd member distinct.1
      · exact .inr h
    simp only [List.length_append, List.length_cons] at this ⊢
    omega

theorem length_le_of_sorted {k : Type} {cmp : a → a → Ordering} [Std.TransCmp cmp] {name : a → k} (same : ∀ x y, cmp x y = .eq ↔ name x = name y)
    {xs : List a} (sorted : Sorted cmp xs) {names : List k} (inside : ∀ x ∈ xs, name x ∈ names) : xs.length ≤ names.length := by
  rw [← List.length_map (f := name)]
  refine length_le_of_nodup (List.pairwise_map.mpr (sorted.imp fun {x y} less eq => ?_)) (by simpa using inside)
  rw [(same x y).mpr eq] at less
  contradiction

/-- A pair of a map with sorted keys is the answer for its key. -/
theorem find_of_mem {k : Type} {cmp : k → k → Ordering} [Std.TransCmp cmp] {xs : List (k × a)} {p : k × a} (sorted : Sorted (onKeys cmp) xs)
    (member : p ∈ xs) : find cmp xs p.1 = some p.2 := by
  induction xs with
  | nil => simp at member
  | cons q xs ih =>
    obtain ⟨y, v⟩ := q
    have sorted := List.pairwise_cons.mp sorted
    rw [find_cons]
    cases member with
    | head => rw [ite_eq_left self]
    | tail _ member =>
      have less : cmp y p.1 = .lt := sorted.1 p member
      rw [ite_eq_right (by rw [gt_of_lt less]; simp)]
      exact ih sorted.2 member

end Fc
