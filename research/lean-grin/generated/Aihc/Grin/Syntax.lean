import Hs

/-!
# The Lean translation of `Aihc.Grin.Syntax`

`aihc-lean` wrote this file from the Haskell module. Do not edit it.
Run `scripts/regenerate.sh` to write it again.
-/

set_option linter.unusedVariables false

namespace Aihc.Grin.Syntax

/-- `Aihc.Grin.Syntax.GrinVecElem` -/
inductive GrinVecElem where
  | Int16ElemRep : GrinVecElem
  | Int32ElemRep : GrinVecElem
  | Int64ElemRep : GrinVecElem
  | Int8ElemRep : GrinVecElem
  | Word8ElemRep : GrinVecElem
  | Word16ElemRep : GrinVecElem
  | Word32ElemRep : GrinVecElem
  | Word64ElemRep : GrinVecElem
  | FloatElemRep : GrinVecElem
  | DoubleElemRep : GrinVecElem
  deriving Repr

def GrinVecElem.beq : GrinVecElem → GrinVecElem → Bool
  | .Int16ElemRep, .Int16ElemRep => true
  | .Int32ElemRep, .Int32ElemRep => true
  | .Int64ElemRep, .Int64ElemRep => true
  | .Int8ElemRep, .Int8ElemRep => true
  | .Word8ElemRep, .Word8ElemRep => true
  | .Word16ElemRep, .Word16ElemRep => true
  | .Word32ElemRep, .Word32ElemRep => true
  | .Word64ElemRep, .Word64ElemRep => true
  | .FloatElemRep, .FloatElemRep => true
  | .DoubleElemRep, .DoubleElemRep => true
  | _, _ => false

instance : BEq GrinVecElem := ⟨GrinVecElem.beq⟩

/-- `Aihc.Grin.Syntax.GrinVecCount` -/
inductive GrinVecCount where
  | Vec16 : GrinVecCount
  | Vec2 : GrinVecCount
  | Vec32 : GrinVecCount
  | Vec4 : GrinVecCount
  | Vec64 : GrinVecCount
  | Vec8 : GrinVecCount
  deriving Repr

def GrinVecCount.beq : GrinVecCount → GrinVecCount → Bool
  | .Vec16, .Vec16 => true
  | .Vec2, .Vec2 => true
  | .Vec32, .Vec32 => true
  | .Vec4, .Vec4 => true
  | .Vec64, .Vec64 => true
  | .Vec8, .Vec8 => true
  | _, _ => false

instance : BEq GrinVecCount := ⟨GrinVecCount.beq⟩

/-- `Aihc.Grin.Syntax.GrinLevity` -/
inductive GrinLevity where
  | Lifted : GrinLevity
  | Unlifted : GrinLevity
  deriving Repr

def GrinLevity.beq : GrinLevity → GrinLevity → Bool
  | .Lifted, .Lifted => true
  | .Unlifted, .Unlifted => true
  | _, _ => false

instance : BEq GrinLevity := ⟨GrinLevity.beq⟩

/-- `Aihc.Grin.Syntax.GrinRep` -/
inductive GrinRep where
  | BoxedRep : GrinLevity → GrinRep
  | IntRep : GrinRep
  | Int8Rep : GrinRep
  | Int16Rep : GrinRep
  | Int32Rep : GrinRep
  | Int64Rep : GrinRep
  | WordRep : GrinRep
  | Word8Rep : GrinRep
  | Word16Rep : GrinRep
  | Word32Rep : GrinRep
  | Word64Rep : GrinRep
  | AddrRep : GrinRep
  | FloatRep : GrinRep
  | DoubleRep : GrinRep
  | SumRep : List GrinRep → GrinRep
  | TupleRep : List GrinRep → GrinRep
  | VecRep : GrinVecCount → GrinVecElem → GrinRep
  deriving Repr

mutual
def GrinRep.beq : GrinRep → GrinRep → Bool
  | .BoxedRep l1, .BoxedRep r1 => (l1 == r1)
  | .IntRep, .IntRep => true
  | .Int8Rep, .Int8Rep => true
  | .Int16Rep, .Int16Rep => true
  | .Int32Rep, .Int32Rep => true
  | .Int64Rep, .Int64Rep => true
  | .WordRep, .WordRep => true
  | .Word8Rep, .Word8Rep => true
  | .Word16Rep, .Word16Rep => true
  | .Word32Rep, .Word32Rep => true
  | .Word64Rep, .Word64Rep => true
  | .AddrRep, .AddrRep => true
  | .FloatRep, .FloatRep => true
  | .DoubleRep, .DoubleRep => true
  | .SumRep l1, .SumRep r1 => GrinRep.beqList l1 r1
  | .TupleRep l1, .TupleRep r1 => GrinRep.beqList l1 r1
  | .VecRep l1 l2, .VecRep r1 r2 => (l1 == r1) && (l2 == r2)
  | _, _ => false
def GrinRep.beqList : List GrinRep → List GrinRep → Bool
  | [], [] => true
  | left :: lefts, right :: rights => GrinRep.beq left right && GrinRep.beqList lefts rights
  | _, _ => false
end

instance : BEq GrinRep := ⟨GrinRep.beq⟩

/-- `Aihc.Grin.Syntax.GrinLiteral` -/
inductive GrinLiteral where
  | GrinLitInt : GrinRep → Int → GrinLiteral
  | GrinLitChar : GrinRep → Char → GrinLiteral
  | GrinLitAddr : Hs.ByteString → GrinLiteral
  deriving Repr

def GrinLiteral.beq : GrinLiteral → GrinLiteral → Bool
  | .GrinLitInt l1 l2, .GrinLitInt r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinLitChar l1 l2, .GrinLitChar r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinLitAddr l1, .GrinLitAddr r1 => (l1 == r1)
  | _, _ => false

instance : BEq GrinLiteral := ⟨GrinLiteral.beq⟩

/-- `Aihc.Grin.Syntax.GrinResultRep` -/
inductive GrinResultRep where
  | ResultRep : GrinRep → GrinResultRep
  | ResultForwarded : GrinResultRep
  deriving Repr

def GrinResultRep.beq : GrinResultRep → GrinResultRep → Bool
  | .ResultRep l1, .ResultRep r1 => (l1 == r1)
  | .ResultForwarded, .ResultForwarded => true
  | _, _ => false

instance : BEq GrinResultRep := ⟨GrinResultRep.beq⟩

/-- `Aihc.Grin.Syntax.GrinVar` -/
structure GrinVar where
  grinVarName : Hs.Text
  grinVarUnique : Int
  grinVarRuntimeRep : GrinRep
  deriving Repr

instance : BEq GrinVar where
  beq left right :=
    (left.grinVarName == right.grinVarName) && (left.grinVarUnique == right.grinVarUnique)

instance : Ord GrinVar where
  compare left right :=
    compare (left.grinVarName, left.grinVarUnique) (right.grinVarName, right.grinVarUnique)

/-- `Aihc.Grin.Syntax.GrinValue` -/
inductive GrinValue where
  | GrinVarValue : GrinVar → GrinValue
  | GrinGlobalValue : Hs.Text → GrinValue
  | GrinLitValue : GrinLiteral → GrinValue
  deriving Repr

def GrinValue.beq : GrinValue → GrinValue → Bool
  | .GrinVarValue l1, .GrinVarValue r1 => (l1 == r1)
  | .GrinGlobalValue l1, .GrinGlobalValue r1 => (l1 == r1)
  | .GrinLitValue l1, .GrinLitValue r1 => (l1 == r1)
  | _, _ => false

instance : BEq GrinValue := ⟨GrinValue.beq⟩

/-- `Aihc.Grin.Syntax.GrinForeignType` -/
inductive GrinForeignType where
  | GrinForeignInt : GrinForeignType
  | GrinForeignInt8 : GrinForeignType
  | GrinForeignInt16 : GrinForeignType
  | GrinForeignInt32 : GrinForeignType
  | GrinForeignInt64 : GrinForeignType
  | GrinForeignWord : GrinForeignType
  | GrinForeignWord8 : GrinForeignType
  | GrinForeignWord16 : GrinForeignType
  | GrinForeignWord32 : GrinForeignType
  | GrinForeignWord64 : GrinForeignType
  | GrinForeignFloat : GrinForeignType
  | GrinForeignDouble : GrinForeignType
  | GrinForeignAddr : GrinForeignType
  | GrinForeignHeapObject : GrinForeignType
  | GrinForeignClosure : GrinForeignType
  | GrinForeignVoid : GrinForeignType
  deriving Repr

def GrinForeignType.beq : GrinForeignType → GrinForeignType → Bool
  | .GrinForeignInt, .GrinForeignInt => true
  | .GrinForeignInt8, .GrinForeignInt8 => true
  | .GrinForeignInt16, .GrinForeignInt16 => true
  | .GrinForeignInt32, .GrinForeignInt32 => true
  | .GrinForeignInt64, .GrinForeignInt64 => true
  | .GrinForeignWord, .GrinForeignWord => true
  | .GrinForeignWord8, .GrinForeignWord8 => true
  | .GrinForeignWord16, .GrinForeignWord16 => true
  | .GrinForeignWord32, .GrinForeignWord32 => true
  | .GrinForeignWord64, .GrinForeignWord64 => true
  | .GrinForeignFloat, .GrinForeignFloat => true
  | .GrinForeignDouble, .GrinForeignDouble => true
  | .GrinForeignAddr, .GrinForeignAddr => true
  | .GrinForeignHeapObject, .GrinForeignHeapObject => true
  | .GrinForeignClosure, .GrinForeignClosure => true
  | .GrinForeignVoid, .GrinForeignVoid => true
  | _, _ => false

instance : BEq GrinForeignType := ⟨GrinForeignType.beq⟩

/-- `Aihc.Grin.Syntax.GrinForeignEffect` -/
inductive GrinForeignEffect where
  | GrinForeignPure : GrinForeignEffect
  | GrinForeignRealWorld : GrinForeignEffect
  deriving Repr

def GrinForeignEffect.beq : GrinForeignEffect → GrinForeignEffect → Bool
  | .GrinForeignPure, .GrinForeignPure => true
  | .GrinForeignRealWorld, .GrinForeignRealWorld => true
  | _, _ => false

instance : BEq GrinForeignEffect := ⟨GrinForeignEffect.beq⟩

/-- `Aihc.Grin.Syntax.GrinForeignSignature` -/
structure GrinForeignSignature where
  grinForeignArgumentTypes : List GrinForeignType
  grinForeignResultType : GrinForeignType
  grinForeignEffect : GrinForeignEffect
  deriving Repr

def GrinForeignSignature.beq : GrinForeignSignature → GrinForeignSignature → Bool
  | .mk l1 l2 l3, .mk r1 r2 r3 => (l1 == r1) && (l2 == r2) && (l3 == r3)

instance : BEq GrinForeignSignature := ⟨GrinForeignSignature.beq⟩

/-- `Aihc.Grin.Syntax.GrinForeignTarget` -/
inductive GrinForeignTarget where
  | GrinForeignFunction : GrinForeignTarget
  | GrinForeignAddress : GrinForeignTarget
  | GrinForeignDynamic : GrinForeignTarget
  | GrinForeignUnsafeFunction : GrinForeignTarget
  | GrinForeignUnsafeDynamic : GrinForeignTarget
  | GrinForeignWrapper : GrinForeignSignature → GrinForeignTarget
  | GrinForeignFunctionAddress : GrinForeignSignature → GrinForeignTarget
  | GrinForeignExport : GrinForeignTarget
  deriving Repr

def GrinForeignTarget.beq : GrinForeignTarget → GrinForeignTarget → Bool
  | .GrinForeignFunction, .GrinForeignFunction => true
  | .GrinForeignAddress, .GrinForeignAddress => true
  | .GrinForeignDynamic, .GrinForeignDynamic => true
  | .GrinForeignUnsafeFunction, .GrinForeignUnsafeFunction => true
  | .GrinForeignUnsafeDynamic, .GrinForeignUnsafeDynamic => true
  | .GrinForeignWrapper l1, .GrinForeignWrapper r1 => (l1 == r1)
  | .GrinForeignFunctionAddress l1, .GrinForeignFunctionAddress r1 => (l1 == r1)
  | .GrinForeignExport, .GrinForeignExport => true
  | _, _ => false

instance : BEq GrinForeignTarget := ⟨GrinForeignTarget.beq⟩

/-- `Aihc.Grin.Syntax.GrinForeignCall` -/
structure GrinForeignCall where
  grinForeignCallName : Hs.Text
  grinForeignCallSymbol : Hs.Text
  grinForeignCallTarget : GrinForeignTarget
  grinForeignCallSignature : GrinForeignSignature
  deriving Repr

def GrinForeignCall.beq : GrinForeignCall → GrinForeignCall → Bool
  | .mk l1 l2 l3 l4, .mk r1 r2 r3 r4 => (l1 == r1) && (l2 == r2) && (l3 == r3) && (l4 == r4)

instance : BEq GrinForeignCall := ⟨GrinForeignCall.beq⟩

/-- `Aihc.Grin.Syntax.GrinEvalUpdate` -/
inductive GrinEvalUpdate where
  | EvalUpdate : GrinEvalUpdate
  | EvalSingleEntry : GrinEvalUpdate
  deriving Repr

def GrinEvalUpdate.beq : GrinEvalUpdate → GrinEvalUpdate → Bool
  | .EvalUpdate, .EvalUpdate => true
  | .EvalSingleEntry, .EvalSingleEntry => true
  | _, _ => false

instance : BEq GrinEvalUpdate := ⟨GrinEvalUpdate.beq⟩

/-- `Aihc.Grin.Syntax.GrinAltCon` -/
inductive GrinAltCon where
  | GrinDataAlt : Hs.Text → Int → GrinAltCon
  | GrinLitAlt : GrinLiteral → GrinAltCon
  | GrinDefaultAlt : GrinAltCon
  deriving Repr

def GrinAltCon.beq : GrinAltCon → GrinAltCon → Bool
  | .GrinDataAlt l1 l2, .GrinDataAlt r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinLitAlt l1, .GrinLitAlt r1 => (l1 == r1)
  | .GrinDefaultAlt, .GrinDefaultAlt => true
  | _, _ => false

instance : BEq GrinAltCon := ⟨GrinAltCon.beq⟩

/-- `Aihc.Grin.Syntax.FunctionName` -/
structure FunctionName where
  unFunctionName : Hs.Text
  deriving Repr

def FunctionName.beq : FunctionName → FunctionName → Bool
  | .mk l1, .mk r1 => (l1 == r1)

instance : BEq FunctionName := ⟨FunctionName.beq⟩

instance : Ord FunctionName where
  compare left right := compare left.unFunctionName right.unFunctionName

/-- `Aihc.Grin.Syntax.GrinNodeTag` -/
inductive GrinNodeTag where
  | GrinConstructor : Hs.Text → Int → GrinNodeTag
  | GrinClosure : FunctionName → List (List GrinRep) → GrinNodeTag
  | GrinThunk : FunctionName → GrinNodeTag
  deriving Repr

def GrinNodeTag.beq : GrinNodeTag → GrinNodeTag → Bool
  | .GrinConstructor l1 l2, .GrinConstructor r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinClosure l1 l2, .GrinClosure r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinThunk l1, .GrinThunk r1 => (l1 == r1)
  | _, _ => false

instance : BEq GrinNodeTag := ⟨GrinNodeTag.beq⟩

/-- `Aihc.Grin.Syntax.GrinNode` -/
structure GrinNode where
  grinNodeTag : GrinNodeTag
  grinNodeFields : List GrinValue
  deriving Repr

def GrinNode.beq : GrinNode → GrinNode → Bool
  | .mk l1 l2, .mk r1 r2 => (l1 == r1) && (l2 == r2)

instance : BEq GrinNode := ⟨GrinNode.beq⟩

mutual
/-- `Aihc.Grin.Syntax.GrinAlt` -/
structure GrinAlt where
  grinAltCon : GrinAltCon
  grinAltBinders : List GrinVar
  grinAltRhs : GrinExpr
/-- `Aihc.Grin.Syntax.GrinExpr` -/
inductive GrinExpr where
  | GrinConstant : List GrinValue → GrinExpr
  | GrinBind : List GrinVar → GrinExpr → GrinExpr → GrinExpr
  | GrinStore : GrinNode → GrinExpr
  | GrinEnsureHeap : GrinValue → List GrinValue → GrinExpr
  | GrinAllocate : GrinValue → GrinValue → List GrinValue → GrinExpr
  | GrinSafepoint : Option GrinValue → List GrinValue → GrinExpr
  | GrinStoreUnchecked : GrinNode → GrinExpr
  | GrinStoreRec : List (GrinVar × GrinNode) → GrinExpr → GrinExpr
  | GrinStoreRecUnchecked : List (GrinVar × GrinNode) → GrinExpr → GrinExpr
  | GrinUpdate : GrinValue → GrinValue → GrinExpr
  | GrinEval : GrinEvalUpdate → GrinRep → GrinValue → GrinExpr
  | GrinCpsEval : GrinEvalUpdate → GrinRep → GrinValue → GrinValue → GrinExpr
  | GrinFetch : GrinNodeTag → GrinValue → GrinExpr
  | GrinIfWhnf : GrinValue → GrinExpr → GrinExpr → GrinExpr
  | GrinCall : GrinResultRep → FunctionName → List GrinValue → GrinExpr
  | GrinPrimitiveCall : GrinRep → Hs.Text → List GrinValue → GrinExpr
  | GrinCpsPrimitiveCall : GrinRep → Hs.Text → List GrinValue → GrinValue → GrinExpr
  | GrinApply : GrinResultRep → GrinValue → List (List GrinValue) → GrinExpr
  | GrinForward : GrinExpr
  | GrinCpsApply : GrinResultRep → GrinValue → List (List GrinValue) → GrinValue → GrinExpr
  | GrinContinue : GrinValue → List GrinValue → GrinExpr
  | GrinCpsRaise : GrinValue → GrinValue → GrinExpr
  | GrinUpdateBlackhole : GrinValue → GrinValue → GrinExpr
  | GrinHalt : List GrinValue → GrinExpr
  | GrinExit : GrinValue → GrinExpr
  | GrinCase : GrinValue → GrinVar → List GrinAlt → GrinExpr
  | GrinThrow : GrinValue → GrinExpr
  | GrinCatch : GrinRep → GrinValue → GrinValue → List GrinValue → GrinExpr
  | GrinForeignCallExpr : GrinForeignCall → List GrinValue → GrinExpr
end
deriving instance Repr for GrinAlt, GrinExpr

mutual
def GrinAlt.beq : GrinAlt → GrinAlt → Bool
  | .mk l1 l2 l3, .mk r1 r2 r3 => (l1 == r1) && (l2 == r2) && GrinExpr.beq l3 r3
def GrinExpr.beq : GrinExpr → GrinExpr → Bool
  | .GrinConstant l1, .GrinConstant r1 => (l1 == r1)
  | .GrinBind l1 l2 l3, .GrinBind r1 r2 r3 => (l1 == r1) && GrinExpr.beq l2 r2 && GrinExpr.beq l3 r3
  | .GrinStore l1, .GrinStore r1 => (l1 == r1)
  | .GrinEnsureHeap l1 l2, .GrinEnsureHeap r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinAllocate l1 l2 l3, .GrinAllocate r1 r2 r3 => (l1 == r1) && (l2 == r2) && (l3 == r3)
  | .GrinSafepoint l1 l2, .GrinSafepoint r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinStoreUnchecked l1, .GrinStoreUnchecked r1 => (l1 == r1)
  | .GrinStoreRec l1 l2, .GrinStoreRec r1 r2 => (l1 == r1) && GrinExpr.beq l2 r2
  | .GrinStoreRecUnchecked l1 l2, .GrinStoreRecUnchecked r1 r2 => (l1 == r1) && GrinExpr.beq l2 r2
  | .GrinUpdate l1 l2, .GrinUpdate r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinEval l1 l2 l3, .GrinEval r1 r2 r3 => (l1 == r1) && (l2 == r2) && (l3 == r3)
  | .GrinCpsEval l1 l2 l3 l4, .GrinCpsEval r1 r2 r3 r4 => (l1 == r1) && (l2 == r2) && (l3 == r3) && (l4 == r4)
  | .GrinFetch l1 l2, .GrinFetch r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinIfWhnf l1 l2 l3, .GrinIfWhnf r1 r2 r3 => (l1 == r1) && GrinExpr.beq l2 r2 && GrinExpr.beq l3 r3
  | .GrinCall l1 l2 l3, .GrinCall r1 r2 r3 => (l1 == r1) && (l2 == r2) && (l3 == r3)
  | .GrinPrimitiveCall l1 l2 l3, .GrinPrimitiveCall r1 r2 r3 => (l1 == r1) && (l2 == r2) && (l3 == r3)
  | .GrinCpsPrimitiveCall l1 l2 l3 l4, .GrinCpsPrimitiveCall r1 r2 r3 r4 => (l1 == r1) && (l2 == r2) && (l3 == r3) && (l4 == r4)
  | .GrinApply l1 l2 l3, .GrinApply r1 r2 r3 => (l1 == r1) && (l2 == r2) && (l3 == r3)
  | .GrinForward, .GrinForward => true
  | .GrinCpsApply l1 l2 l3 l4, .GrinCpsApply r1 r2 r3 r4 => (l1 == r1) && (l2 == r2) && (l3 == r3) && (l4 == r4)
  | .GrinContinue l1 l2, .GrinContinue r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinCpsRaise l1 l2, .GrinCpsRaise r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinUpdateBlackhole l1 l2, .GrinUpdateBlackhole r1 r2 => (l1 == r1) && (l2 == r2)
  | .GrinHalt l1, .GrinHalt r1 => (l1 == r1)
  | .GrinExit l1, .GrinExit r1 => (l1 == r1)
  | .GrinCase l1 l2 l3, .GrinCase r1 r2 r3 => (l1 == r1) && (l2 == r2) && GrinAlt.beqList l3 r3
  | .GrinThrow l1, .GrinThrow r1 => (l1 == r1)
  | .GrinCatch l1 l2 l3 l4, .GrinCatch r1 r2 r3 r4 => (l1 == r1) && (l2 == r2) && (l3 == r3) && (l4 == r4)
  | .GrinForeignCallExpr l1 l2, .GrinForeignCallExpr r1 r2 => (l1 == r1) && (l2 == r2)
  | _, _ => false
def GrinAlt.beqList : List GrinAlt → List GrinAlt → Bool
  | [], [] => true
  | left :: lefts, right :: rights => GrinAlt.beq left right && GrinAlt.beqList lefts rights
  | _, _ => false
end

instance : BEq GrinAlt := ⟨GrinAlt.beq⟩

instance : BEq GrinExpr := ⟨GrinExpr.beq⟩

/-- `Aihc.Grin.Syntax.GrinFunction` -/
structure GrinFunction where
  grinFunctionName : FunctionName
  grinFunctionParameters : List GrinVar
  grinFunctionResultRep : GrinResultRep
  grinFunctionBody : GrinExpr
  deriving Repr

def GrinFunction.beq : GrinFunction → GrinFunction → Bool
  | .mk l1 l2 l3 l4, .mk r1 r2 r3 r4 => (l1 == r1) && (l2 == r2) && (l3 == r3) && (l4 == r4)

instance : BEq GrinFunction := ⟨GrinFunction.beq⟩

/-- `Aihc.Grin.Syntax.liftedGrinRep` -/
def liftedGrinRep : GrinRep :=
  GrinRep.BoxedRep GrinLevity.Lifted

/-- `Aihc.Grin.Syntax.liftedResultRep` -/
def liftedResultRep : GrinResultRep :=
  GrinResultRep.ResultRep liftedGrinRep

/-- `Aihc.Grin.Syntax.isMatchFailure` -/
def isMatchFailure (expression : GrinExpr) : Bool :=
  match expression with
  | .GrinCase _ _ [] => true
  | _ => false

/-- `Aihc.Grin.Syntax.isLiftedRuntimeRep` -/
def isLiftedRuntimeRep (runtimeRep : GrinRep) : Bool :=
  runtimeRep == liftedGrinRep

/-- `Aihc.Grin.Syntax.grinValueRuntimeRep` -/
def grinValueRuntimeRep (value : GrinValue) : GrinRep :=
  match value with
  | .GrinVarValue var => var.grinVarRuntimeRep
  | .GrinGlobalValue _ => liftedGrinRep
  | .GrinLitValue literal =>
    match literal with
    | .GrinLitInt runtimeRep _ => runtimeRep
    | .GrinLitChar runtimeRep _ => runtimeRep
    | .GrinLitAddr _ => GrinRep.AddrRep

end Aihc.Grin.Syntax
