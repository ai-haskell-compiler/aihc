import Grin.Containers.Map
import Grin.Run

/-!
# The generated equality tests

The simplifier compares names, tags, and expressions with `==`. The translator
writes these tests as functions. This file proves what the result `True` means.
Two texts are equal when they have the same contents.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-! ## Names -/

theorem textEq_iff (x y : Data.Text.Internal.Text) : Data.Text.«$fEqText$c==» x y = .True ↔ nameOf x = nameOf y := by
  obtain ⟨xs, i, m⟩ := x; obtain ⟨ys, j, n⟩ := y
  simp only [Data.Text.«$fEqText$c==», GHC.Internal.Classes.«$fEqInt$c==», Primop.«==#», Primop.truth, nameOf, textBytes,
    textLength, Prod.mk.injEq]
  by_cases same : m = n
  · subst same
    have step := compareFrom_eq xs ys .eq (Primop.position m) (Primop.position m) (Primop.position i) (Primop.position j)
      (fun h => absurd h (Nat.lt_irrefl _)) (fun h => absurd h (Nat.lt_irrefl _))
    simp only [Nat.min_self] at step
    have one : (m == m) = true := beq_self_eq_true m
    simp only [one, ite_true, show ¬(1 : Int64) = 0 from by decide, ite_false]
    show (GHC.Internal.Classes.«$fEqInt$c==» (.«I#» (Primop.compareFrom xs _ ys _ _)) (.«I#» 0)) = .True ↔ _
    generalize Primop.compareFrom xs _ ys _ _ = result at step ⊢
    have zero : GHC.Internal.Classes.«$fEqInt$c==» (.«I#» result) (.«I#» 0) = .True ↔ bytesThen result .eq = .EQ := by
      simp only [GHC.Internal.Classes.«$fEqInt$c==», Primop.«==#», Primop.truth, bytesThen, compareInt_eq, intOrder, compareOn,
        intValue]
      cases order : compare result.toInt (Int64.toInt 0)
      all_goals simp only [ordering]
      · have : result ≠ 0 := by rintro rfl; simp at order
        simp [this]
      · have : result = 0 := Int64.toInt_inj.mp (Std.LawfulEqCmp.compare_eq_iff_eq.mp order)
        simp [this]
      · have : result ≠ 0 := by rintro rfl; simp at order
        simp [this]
    rw [zero, step]
    cases order : compare (bytesFrom xs (Primop.position i) (Primop.position m)) (bytesFrom ys (Primop.position j) (Primop.position m))
    · exact iff_of_false (fun h => by cases h) (by rintro ⟨h, _⟩; rw [h] at order; simp at order)
    · exact iff_of_true rfl ⟨Std.LawfulEqCmp.compare_eq_iff_eq.mp order, trivial⟩
    · exact iff_of_false (fun h => by cases h) (by rintro ⟨h, _⟩; rw [h] at order; simp at order)
  · have : m.toInt ≠ n.toInt := fun h => same (Int64.toInt_inj.mp h)
    simp [same, this]

theorem functionEq_iff (x y : FunctionName) : Data.Text.«$fEqText$c==» x y = .True ↔ nameOf x = nameOf y := textEq_iff x y

/-- Two variables are equal when they have the same key. -/
theorem varEq_iff (x y : GrinVar) : «$fEqGrinVar$c==» x y = .True ↔ key x = key y := by
  have int : ∀ a b, GHC.Internal.Classes.«$fEqInt$c==» a b = .True ↔ intValue a = intValue b := by
    rintro ⟨a⟩ ⟨b⟩
    simp only [GHC.Internal.Classes.«$fEqInt$c==», Primop.«==#», Primop.truth, intValue, Int64.toInt_inj]
    by_cases h : a = b <;> simp [h]
  rw [key, key, Prod.mk.injEq, ← textEq_iff, ← int, «$fEqGrinVar$c==»]
  cases Data.Text.«$fEqText$c==» (grinVarName x) (grinVarName y) <;> simp

/-! ## Representations -/

theorem levityEq_iff (x y : GrinLevity) : «$fEqGrinLevity$c==» x y = .True ↔ x = y := by
  cases x <;> cases y <;> simp [«$fEqGrinLevity$c==»]

theorem vecCountEq_iff (x y : GrinVecCount) : «$fEqGrinVecCount$c==» x y = .True ↔ x = y := by
  cases x <;> cases y <;> first | exact iff_of_true rfl rfl | exact iff_of_false (fun h => by cases h) (fun h => by cases h)

theorem vecElemEq_iff (x y : GrinVecElem) : «$fEqGrinVecElem$c==» x y = .True ↔ x = y := by
  cases x <;> cases y <;> first | exact iff_of_true rfl rfl | exact iff_of_false (fun h => by cases h) (fun h => by cases h)

/-- The test always has a result, and it decides if the two values are equal. -/
def Decides (result : Option GHC.Types.Bool) (claim : Prop) : Prop :=
  ∃ answer, result = some answer ∧ (answer = .True ↔ claim)

theorem Decides.iff (h : Decides result claim) : result = some .True ↔ claim := by
  obtain ⟨answer, rfl, iff⟩ := h
  simpa using iff

theorem Decides.cases (h : Decides result claim) : (result = some .True ∧ claim) ∨ (result = some .False ∧ ¬claim) := by
  obtain ⟨answer, rfl, iff⟩ := h
  cases answer <;> simp_all

mutual
theorem repEq_decides : ∀ x y : GrinRep, Decides («$fEqGrinRep$c==» x y) (x = y)
  | .SumRep xs, y => by
    rw [«$fEqGrinRep$c==».eq_def]
    cases y <;> first | (simpa using repsEq_decides xs _) | exact ⟨_, rfl, by simp⟩
  | .TupleRep xs, y => by
    rw [«$fEqGrinRep$c==».eq_def]
    cases y <;> first | (simpa using repsEq_decides xs _) | exact ⟨_, rfl, by simp⟩
  | .BoxedRep l, y => by
    rw [«$fEqGrinRep$c==».eq_def]
    cases y <;> exact ⟨_, rfl, by simp [levityEq_iff]⟩
  | .VecRep c e, y => by
    rw [«$fEqGrinRep$c==».eq_def]
    cases y
    case VecRep c' e' =>
      dsimp only
      have := vecCountEq_iff c c'
      cases h : «$fEqGrinVecCount$c==» c c' <;> simp only [h, reduceCtorEq, false_iff, true_iff] at this
      · exact ⟨_, rfl, by simp [this]⟩
      · exact ⟨_, rfl, by simp [this, vecElemEq_iff]⟩
    all_goals exact ⟨_, rfl, by simp⟩
  | .IntRep, y | .Int8Rep, y | .Int16Rep, y | .Int32Rep, y | .Int64Rep, y
  | .WordRep, y | .Word8Rep, y | .Word16Rep, y | .Word32Rep, y | .Word64Rep, y
  | .AddrRep, y | .FloatRep, y | .DoubleRep, y => by
    rw [«$fEqGrinRep$c==».eq_def]
    cases y <;> exact ⟨_, rfl, by simp⟩
theorem repsEq_decides : ∀ xs ys : GHC.Types.«[]» GrinRep, Decides («$fEqGrinRep$c==.$fEqList$c==» xs ys) (xs = ys)
  | .«[]», ys => by
    rw [«$fEqGrinRep$c==.$fEqList$c==».eq_def]
    cases ys <;> exact ⟨_, rfl, by simp⟩
  | .«:» x xs, ys => by
    rw [«$fEqGrinRep$c==.$fEqList$c==».eq_def]
    cases ys with
    | «[]» => exact ⟨_, rfl, by simp⟩
    | «:» y ys =>
      dsimp only
      rcases (repEq_decides x y).cases with ⟨eq, same⟩ | ⟨eq, other⟩
      · subst same
        simp only [eq, Option.bind_some, GHC.Types.«[]».«:».injEq, true_and]; exact repsEq_decides xs ys
      · exact ⟨.False, by simp [eq], by simp [other]⟩
end

/-- The answer of the test for representations. -/
def sameRep (x y : GrinRep) : Bool :=
  match «$fEqGrinRep$c==» x y with
  | some .True => true
  | _ => false

theorem repEq_eq (x y : GrinRep) : «$fEqGrinRep$c==» x y = some (boolean (sameRep x y)) := by
  unfold sameRep
  rcases (repEq_decides x y).cases with ⟨eq, _⟩ | ⟨eq, _⟩ <;> rw [eq] <;> rfl

/-! ## Lists -/

/-- The elements in the same position are related. -/
inductive Together {a b : Type} (R : a → b → Prop) : List a → List b → Prop
  | nil : Together R [] []
  | cons : R x y → Together R xs ys → Together R (x :: xs) (y :: ys)

/-- The test for lists, from the test for elements. -/
theorem listEq_decides {a : Type} {dEq : GHC.Classes.«$Dict$Eq» a} {same : a → a → Prop}
    (each : ∀ x y, Decides (((GHC.Classes.«==» a dEq) x).bind fun f => f y) (same x y)) :
    ∀ xs ys, Decides (GHC.Internal.Classes.«$fEqList$c==» a dEq xs ys) (Together same (items xs) (items ys))
  | .«[]», ys => by
    rw [GHC.Internal.Classes.«$fEqList$c==».eq_def]
    cases ys
    · exact ⟨_, rfl, iff_of_true rfl .nil⟩
    · exact ⟨_, rfl, iff_of_false (fun h => by cases h) (fun h => by cases h)⟩
  | .«:» x xs, ys => by
    rw [GHC.Internal.Classes.«$fEqList$c==».eq_def]
    cases ys with
    | «[]» => exact ⟨_, rfl, iff_of_false (fun h => by cases h) (fun h => by cases h)⟩
    | «:» y ys =>
      dsimp only
      rcases (each x y).cases with ⟨eq, first⟩ | ⟨eq, other⟩
      · obtain ⟨answer, rest, iff⟩ := listEq_decides each xs ys
        refine ⟨answer, by simp only [eq, Option.bind_some, rest], iff.trans ⟨.cons first, fun h => ?_⟩⟩
        cases h; assumption
      · refine ⟨.False, by simp only [eq, Option.bind_some], iff_of_false (fun h => by cases h) fun h => ?_⟩
        cases h; contradiction

theorem Together.eq {a : Type} : ∀ {xs ys : GHC.Types.«[]» a}, Together (· = ·) (items xs) (items ys) ↔ xs = ys
  | .«[]», .«[]» => iff_of_true .nil rfl
  | .«[]», .«:» _ _ => iff_of_false (fun h => by cases h) (fun h => by cases h)
  | .«:» _ _, .«[]» => iff_of_false (fun h => by cases h) (fun h => by cases h)
  | .«:» x xs, .«:» y ys => by
    constructor
    · intro h
      cases h with
      | cons first rest => rw [first, Together.eq.mp rest]
    · rintro ⟨⟩; exact .cons rfl (Together.eq.mpr rfl)

/-! ## Tags -/

theorem shapesEq_decides (xs ys) : Decides (GHC.Internal.Classes.«$fEqList$c==» _ «$dEq$2» xs ys) (xs = ys) := by
  have inner : ∀ xs ys, Decides (GHC.Internal.Classes.«$fEqList$c==» _ «$fEqGrinRep» xs ys) (xs = ys) := fun xs ys => by
    have := listEq_decides (dEq := «$fEqGrinRep») repEq_decides xs ys
    rwa [Together.eq] at this
  have := listEq_decides (dEq := «$dEq$2») inner xs ys
  rwa [Together.eq] at this

theorem sameTag_iff {x y : Tag} : sameTag x y = true ↔ x = y := by
  have shapes : ∀ xs ys, sameShapes xs ys = true ↔ xs = ys := by
    intro xs ys
    unfold sameShapes
    rcases (shapesEq_decides xs ys).cases with ⟨eq, same⟩ | ⟨eq, other⟩
    · subst same; simp only [eq]
    · simp only [eq, other, Bool.false_eq_true]
  cases x <;> cases y <;> simp [sameTag, shapes]

/-- The test for tags. -/
theorem tagEq_decides (x y : GrinNodeTag) : Decides («$fEqGrinNodeTag$c==» x y) (tagOf x = tagOf y) := by
  cases x <;> cases y <;> simp only [«$fEqGrinNodeTag$c==», «$fEqFunctionName», Data.Text.«$fEqText», Option.bind_some, tagOf,
    Tag.con.injEq, Tag.closure.injEq, Tag.thunk.injEq, reduceCtorEq, ← textEq_iff]
  case GrinConstructor.GrinConstructor f m g n =>
    cases Data.Text.«$fEqText$c==» f g
    · exact ⟨_, rfl, by simp⟩
    · refine ⟨_, rfl, ?_⟩
      simp only [GHC.Internal.Classes.«$fEqInt$c==», Primop.«==#», Primop.truth, true_and]
      by_cases h : m = n <;> simp [h]
  case GrinClosure.GrinClosure f xs g ys =>
    cases Data.Text.«$fEqText$c==» f g
    · exact ⟨_, rfl, by simp⟩
    · simpa using shapesEq_decides xs ys
  case GrinThunk.GrinThunk => exact ⟨_, rfl, .rfl⟩
  all_goals exact ⟨_, rfl, by simp⟩

end Grin
