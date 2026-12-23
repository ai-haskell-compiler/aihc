import Grin.Invariant

/-!
# The generated equality tests

The simplifier compares tags and expressions with `==`. The translator writes
these tests as functions. This file proves what `true` means.
-/

namespace Aihc.Grin.Syntax

theorem GrinLevity.beq_eq : ∀ a b : GrinLevity, a.beq b = true ↔ a = b := by
  intro a b; cases a <;> cases b <;> simp [GrinLevity.beq]

theorem GrinVecCount.beq_eq : ∀ a b : GrinVecCount, a.beq b = true ↔ a = b := by
  intro a b; cases a <;> cases b <;> simp [GrinVecCount.beq]

theorem GrinVecElem.beq_eq : ∀ a b : GrinVecElem, a.beq b = true ↔ a = b := by
  intro a b; cases a <;> cases b <;> simp [GrinVecElem.beq]

mutual
theorem GrinRep.beq_eq : ∀ a b : GrinRep, a.beq b = true ↔ a = b
  | .SumRep as, b => by
    cases b <;> simp [GrinRep.beq, GrinRep.beqList_eq as]
  | .TupleRep as, b => by
    cases b <;> simp [GrinRep.beq, GrinRep.beqList_eq as]
  | .BoxedRep l, b => by
    cases b <;> simp [GrinRep.beq, BEq.beq, GrinLevity.beq_eq]
  | .VecRep c e, b => by
    cases b <;> simp [GrinRep.beq, BEq.beq, GrinVecCount.beq_eq, GrinVecElem.beq_eq]
  | .IntRep, b | .Int8Rep, b | .Int16Rep, b | .Int32Rep, b | .Int64Rep, b
  | .WordRep, b | .Word8Rep, b | .Word16Rep, b | .Word32Rep, b | .Word64Rep, b
  | .AddrRep, b | .FloatRep, b | .DoubleRep, b => by
    cases b <;> simp [GrinRep.beq]
theorem GrinRep.beqList_eq : ∀ as bs : List GrinRep, GrinRep.beqList as bs = true ↔ as = bs
  | [], bs => by cases bs <;> simp [GrinRep.beqList]
  | a :: as, bs => by
    cases bs <;> simp [GrinRep.beqList, GrinRep.beq_eq a, GrinRep.beqList_eq as]
end

instance : LawfulBEq GrinRep where
  eq_of_beq h := (GrinRep.beq_eq _ _).mp h
  rfl := (GrinRep.beq_eq _ _).mpr rfl

theorem FunctionName.beq_eq : ∀ a b : FunctionName, a.beq b = true ↔ a = b := by
  intro ⟨a⟩ ⟨b⟩; simp [FunctionName.beq]

instance : LawfulBEq FunctionName where
  eq_of_beq h := (FunctionName.beq_eq _ _).mp h
  rfl := (FunctionName.beq_eq _ _).mpr rfl

instance : LawfulBEq GrinNodeTag where
  eq_of_beq {a b} h := by
    change a.beq b = true at h
    cases a <;> cases b <;> simp_all [GrinNodeTag.beq]
  rfl {a} := by
    change a.beq a = true
    cases a <;> simp [GrinNodeTag.beq]

instance : LawfulBEq GrinLiteral where
  eq_of_beq {a b} h := by
    change a.beq b = true at h
    cases a <;> cases b <;> simp_all [GrinLiteral.beq]
  rfl {a} := by
    change a.beq a = true
    cases a <;> simp [GrinLiteral.beq]

end Aihc.Grin.Syntax

namespace Grin

open Aihc.Grin.Syntax

variable {P : Program}

/-- Equal operands have equal values. The test ignores the runtime
representation of a variable, and the value of a variable does so, too. -/
theorem value_beq {v w : GrinValue} (same : (v == w) = true) : value P ρ v = value P ρ w := by
  change v.beq w = true at same
  cases v <;> cases w <;> simp only [GrinValue.beq, Bool.false_eq_true] at same
  · exact congrArg ρ (beq_eq.mp same)
  · rw [eq_of_beq same]
  · rw [eq_of_beq same]

theorem values_beq : ∀ {vs ws : List GrinValue}, (vs == ws) = true → values P ρ vs = values P ρ ws
  | [], [], _ => rfl
  | [], _ :: _, same | _ :: _, [], same => by simp at same
  | v :: vs, w :: ws, same => by
    rw [List.cons_beq_cons, Bool.and_eq_true] at same
    simp only [values, value_beq same.1, values_beq same.2]

/-- An expression that is equal to a constant is a constant with the same
values. -/
theorem constant_beq {e : GrinExpr} (same : (e == .GrinConstant vs) = true) :
    ∃ us, e = .GrinConstant us ∧ ∀ ρ, values P ρ us = values P ρ vs := by
  change e.beq _ = true at same
  cases e <;> simp only [GrinExpr.beq, Bool.false_eq_true] at same
  exact ⟨_, rfl, fun ρ => values_beq same⟩

end Grin
