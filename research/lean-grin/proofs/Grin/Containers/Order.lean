import Fc.Aihc.Grin.Syntax
import Std.Data.TreeMap.Lemmas

/-!
# The orders of the program

`Orders dOrd cmp` says that `compare` of a translated `Ord` instance always has
a result, and that `cmp` gives the same result. The proofs about sets and maps
need an order `cmp` that is transitive. This file proves both facts for the
types of the keys that the GRIN passes use.
-/

namespace Fc
open GHC.Types GHC.Internal.Classes

namespace Containers

/-- The Haskell value of an ordering. -/
def ordering : _root_.Ordering → GHC.Types.Ordering
  | .lt => .LT
  | .eq => .EQ
  | .gt => .GT

/-- `cmp` is the order of the instance `dOrd`. -/
def Orders {a : Type} (dOrd : GHC.Classes.«$Dict$Ord» a) (cmp : a → a → _root_.Ordering) : Prop :=
  ∀ x y, ((GHC.Classes.compare a dOrd) x).bind (fun f => f y) = some (ordering (cmp x y))

/-! ## `Int` -/

def intValue : GHC.Types.Int → _root_.Int
  | .«I#» x => x.toInt

def intOrder : GHC.Types.Int → GHC.Types.Int → _root_.Ordering := compareOn intValue

instance : Std.TransCmp intOrder := inferInstanceAs (Std.TransCmp (compareOn intValue))

theorem compareInt_eq (x y : GHC.Types.Int) : compareInt x y = ordering (intOrder x y) := by
  obtain ⟨x⟩ := x; obtain ⟨y⟩ := y
  simp only [compareInt, intOrder, compareOn, intValue, Primop.«compareInt#», Int64.lt_iff_toInt_lt, ← Int64.toInt_inj]
  rcases Int.lt_trichotomy x.toInt y.toInt with h | h | h
  · simp only [h, ite_true, Std.compare_eq_lt.mpr h]; rfl
  · simp only [h, Std.LawfulEqCmp.compare_eq_iff_eq.mpr, Int.lt_irrefl, ite_true, ite_false]; rfl
  · have : ¬ x.toInt < y.toInt := by omega
    have : ¬ x.toInt = y.toInt := by omega
    simp only [*, ite_false, Std.compare_eq_gt.mpr h]; rfl

theorem int_orders : Orders «$fOrdInt» intOrder := fun x y => congrArg some (compareInt_eq x y)

/-! ## `Text`

The order of a text is the order of its bytes, and then the order of its length.
The length is only important when a text is not correct: its length is negative. -/

/-- The bytes from a position. -/
def bytesFrom (bytes : ByteArray) (start : Nat) : Nat → List UInt8
  | 0 => []
  | count + 1 => Primop.byte bytes start :: bytesFrom bytes (start + 1) count

def textBytes : Data.Text.Internal.Text → List UInt8
  | .Text bytes start length => bytesFrom bytes (Primop.position start) (Primop.position length)

def textLength : Data.Text.Internal.Text → _root_.Int
  | .Text _ _ length => length.toInt

def textOrder : Data.Text.Internal.Text → Data.Text.Internal.Text → _root_.Ordering :=
  compareLex (compareOn textBytes) (compareOn textLength)

instance : Std.TransCmp textOrder :=
  inferInstanceAs (Std.TransCmp (compareLex (compareOn textBytes) (compareOn textLength)))

/-- The result of a comparison of bytes, and then `rest`. -/
def bytesThen (result : Primop.«Int#») (rest : _root_.Ordering) : GHC.Types.Ordering :=
  match compareInt (.«I#» result) (.«I#» 0) with
  | .LT => .LT
  | .EQ => ordering rest
  | .GT => .GT

theorem compareFrom_eq (x y : ByteArray) (rest : _root_.Ordering) (m n i j : Nat) (less : m < n → rest = .lt)
    (more : n < m → rest = .gt) :
    bytesThen (Primop.compareFrom x i y j (min m n)) rest =
      ordering ((compare (bytesFrom x i m) (bytesFrom y j n)).then rest) := by
  induction m generalizing n i j with
  | zero => cases n with
    | zero => rfl
    | succ n => rw [less (by omega)]; rfl
  | succ m ih => cases n with
    | zero => rw [more (by omega)]; rfl
    | succ n =>
      rw [Nat.succ_min_succ]
      simp only [bytesFrom, Primop.compareFrom, List.compare_cons_cons]
      rcases h : compare (Primop.byte x i) (Primop.byte y j) with _ | _ | _
      · simp only [Std.compare_eq_lt.mp h, ite_true]; rfl
      · have h := Std.LawfulEqCmp.compare_eq_iff_eq.mp h
        simp only [h, UInt8.lt_irrefl, ite_false]
        exact ih n (i + 1) (j + 1) (fun _ => less (by omega)) (fun _ => more (by omega))
      · have h := Std.compare_eq_gt.mp h
        simp only [h, UInt8.lt_asymm h, ite_true, ite_false]; rfl

theorem compareText_unfold (xs ys : ByteArray) (i j m n least : Primop.«Int#»)
    (h : «$fOrdInt$cmin» (.«I#» m) (.«I#» n) = .«I#» least) :
    Data.Text.compareText (.Text xs i m) (.Text ys j n) =
      match compareInt (.«I#» (Primop.«compareByteArrays#» xs i ys j least)) (.«I#» 0) with
      | .LT => .LT
      | .EQ => compareInt (.«I#» m) (.«I#» n)
      | .GT => .GT := by
  unfold Data.Text.compareText
  simp only [h, Data.Text.Array.compareInternal]
  cases compareInt (.«I#» (Primop.«compareByteArrays#» xs i ys j least)) (.«I#» 0) <;> rfl

theorem min_eq (m n : Primop.«Int#») : «$fOrdInt$cmin» (.«I#» m) (.«I#» n) = .«I#» (if m ≤ n then m else n) := by
    by_cases h : m ≤ n <;> simp [«$fOrdInt$cmin», «$fOrdInt$c<=», «isTrue#», Primop.«<=#», Primop.truth, h]

theorem compareText_eq (x y : Data.Text.Internal.Text) : Data.Text.compareText x y = ordering (textOrder x y) := by
  obtain ⟨xs, i, m⟩ := x; obtain ⟨ys, j, n⟩ := y
  have place : Primop.position (if m ≤ n then m else n) = min (Primop.position m) (Primop.position n) := by
    simp only [Primop.position, Int64.le_iff_toInt_le]; split <;> omega
  have step := compareFrom_eq xs ys (compare m.toInt n.toInt) (Primop.position m) (Primop.position n)
    (Primop.position i) (Primop.position j)
    (fun h => Std.compare_eq_lt.mpr (by simp only [Primop.position] at h; omega))
    (fun h => Std.compare_eq_gt.mpr (by simp only [Primop.position] at h; omega))
  rw [← place] at step
  have last : compareInt (.«I#» m) (.«I#» n) = ordering (compare m.toInt n.toInt) := compareInt_eq _ _
  rw [compareText_unfold _ _ _ _ _ _ _ (min_eq m n), last]
  exact step

theorem text_orders : Orders Data.Text.«$fOrdText» textOrder := fun x y => congrArg some (compareText_eq x y)

/-! ## Pairs -/

def pairValue {a b : Type} : GHC.Tuple.Tuple2 a b → a × b
  | .«(,)» x y => (x, y)

def pairOrder {a b : Type} (first : a → a → _root_.Ordering) (second : b → b → _root_.Ordering) :
    GHC.Tuple.Tuple2 a b → GHC.Tuple.Tuple2 a b → _root_.Ordering :=
  fun x y => (first (pairValue x).1 (pairValue y).1).then (second (pairValue x).2 (pairValue y).2)

instance {a b : Type} (first : a → a → _root_.Ordering) (second : b → b → _root_.Ordering) [Std.TransCmp first]
    [Std.TransCmp second] : Std.TransCmp (pairOrder first second) := by
  have left : Std.TransCmp (fun x y : GHC.Tuple.Tuple2 a b => first (pairValue x).1 (pairValue y).1) :=
    { eq_swap := Std.OrientedCmp.eq_swap, isLE_trans := Std.TransCmp.isLE_trans }
  have right : Std.TransCmp (fun x y : GHC.Tuple.Tuple2 a b => second (pairValue x).2 (pairValue y).2) :=
    { eq_swap := Std.OrientedCmp.eq_swap, isLE_trans := Std.TransCmp.isLE_trans }
  exact inferInstanceAs (Std.TransCmp (compareLex _ _))

theorem pair_orders {a b : Type} {first : a → a → _root_.Ordering} {second : b → b → _root_.Ordering}
    {dOrd dOrd' : _} (hf : Orders dOrd first) (hs : Orders dOrd' second) :
    Orders (Prelude.«$fOrdTuple2ab» a b dOrd dOrd') (pairOrder first second) := by
  rintro ⟨x, y⟩ ⟨x', y'⟩
  simp only [GHC.Classes.compare, Prelude.«$fOrdTuple2ab», Option.bind_some]
  simp only [Prelude.comparePair, hf x x', Option.bind_some, pairOrder, pairValue]
  cases first x x' <;> simp only [ordering, Ordering.then]
  exact hs y y'

/-! ## The keys of the GRIN passes -/

open Aihc.Grin.Syntax

theorem functionName_orders : Orders «$fOrdFunctionName» textOrder := text_orders

/-- The order of a variable uses the name and the number. It does not use the
representation. -/
def varOrder (x y : GrinVar) : _root_.Ordering :=
  pairOrder textOrder intOrder (.«(,)» (grinVarName x) (grinVarUnique x)) (.«(,)» (grinVarName y) (grinVarUnique y))

instance : Std.TransCmp varOrder where
  eq_swap := Std.OrientedCmp.eq_swap (cmp := pairOrder textOrder intOrder)
  isLE_trans := Std.TransCmp.isLE_trans (cmp := pairOrder textOrder intOrder)

theorem grinVar_orders : Orders «$fOrdGrinVar» varOrder := by
  intro x y
  have pair := pair_orders text_orders int_orders (.«(,)» (grinVarName x) (grinVarUnique x)) (.«(,)» (grinVarName y) (grinVarUnique y))
  simp only [GHC.Classes.compare, «$fOrdGrinVar», «$fOrdGrinVar$ccompare», Option.bind_some]
  exact pair

end Containers
end Fc
