import Grin.Machine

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
