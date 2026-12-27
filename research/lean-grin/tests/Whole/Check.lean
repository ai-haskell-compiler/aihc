import Fc.Aihc.Grin.Simplify
import Fc.Containers

/-!
# The comparison of Haskell with the translation of the whole program

`Fixtures.lean` and `Random.lean` have inputs, and the results of the Haskell
functions. Each `#guard` runs the code that `aihc-fc-lean` made from the System
FC of the program: the simplifier, `containers`, `text`, and `base`. No library function has a Lean version of its own, except those in
`runtime/Primop.lean` and `runtime/External`.

The comparison uses the printed form of a result, because the generated `==`
ignores the runtime representation of a variable.

These are tests and not proofs. They look for defects of the translator and of
the operations in `runtime`.
-/

namespace Whole

open Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Simplify

abbrev Text := Fc.Data.Text.Internal.Text
abbrev Pair := Fc.GHC.Tuple.Tuple2
abbrev HsList := Fc.GHC.Types.«[]»
abbrev HsMap := Fc.Data.Map.Internal.Map
abbrev HsSet := Fc.Data.Set.Internal.Set

/-! ## Inputs -/

def list {α : Type} : List α → HsList α
  | [] => .«[]»
  | first :: rest => .«:» first (list rest)

def unlist {α : Type} : HsList α → List α
  | .«[]» => []
  | .«:» first rest => first :: unlist rest

abbrev pair {α β : Type} (left : α) (right : β) : Pair α β := .«(,)» left right
abbrev just {α : Type} (value : α) : Fc.GHC.Prim.Base.Maybe α := .Just value
abbrev nothing {α : Type} : Fc.GHC.Prim.Base.Maybe α := .Nothing

def text (value : String) : Text := .Text value.toUTF8 0 (Int64.ofNat value.utf8ByteSize)

instance : Coe String Text := ⟨text⟩
instance (n : Nat) : OfNat Fc.GHC.Types.Int n := ⟨.«I#» (Int64.ofNat n)⟩
instance : Neg Fc.GHC.Types.Int := ⟨fun | .«I#» n => .«I#» (-n)⟩
instance (n : Nat) : OfNat Fc.GHC.Prim.Integer.Integer n := ⟨.IS (Int64.ofNat n)⟩
instance : Neg Fc.GHC.Prim.Integer.Integer := ⟨fun | .IS n => .IS (-n) | other => other⟩

abbrev functionName (name : String) : FunctionName := text name
abbrev character (code : Nat) : Primop.«Char#» := .ofNat code
def bytes (items : List UInt8) : Fc.Data.ByteString.Internal.«Type».ByteString :=
  .BS (Primop.addrBytes items) .FinalPtr (Int64.ofNat items.length)

instance {κ α : Type} : Inhabited (HsMap κ α) := ⟨.Tip⟩
instance {α : Type} : Inhabited (HsSet α) := ⟨.Tip⟩

/-- The function that makes a map for a type of keys. -/
class MapKey (κ : Type) where
  fromList : {α : Type} → HsList (Pair κ α) → Option (HsMap κ α)

/-- The function that makes a set for a type of elements. -/
class SetElement (α : Type) where
  fromList : HsList α → Option (HsSet α)

instance : MapKey Text := ⟨fun {α} => Fc.Containers.textMap α⟩
instance : MapKey GrinVar := ⟨fun {α} => Fc.Containers.varMap α⟩
instance : MapKey (Pair Text (HsList GrinVar)) := ⟨fun {α} => Fc.Containers.pointerMap α⟩
instance : SetElement Text := ⟨Fc.Containers.functionSet⟩
instance : SetElement GrinVar := ⟨Fc.Containers.varSet⟩

def entries {κ α : Type} [MapKey κ] (items : List (Pair κ α)) : HsMap κ α := (MapKey.fromList (list items)).get!
def elements {α : Type} [SetElement α] (items : List α) : HsSet α := (SetElement.fromList (list items)).get!

/-! ## Results -/

def showBytes (value : ByteArray) (start count : Int64) : String :=
  toString (value.extract (Primop.position start) (Primop.position (start + count))).toList

instance : Repr ByteArray := ⟨fun value _ => showBytes value 0 (Int64.ofNat value.size)⟩
instance : Repr Text := ⟨fun | .Text value start count, _ => showBytes value start count⟩
instance : Repr Fc.Data.ByteString.Internal.«Type».ByteString := ⟨fun | .BS address _ count, _ => showBytes address.bytes address.offset count⟩
instance {α : Type} [Repr α] : Repr (HsList α) := ⟨fun value _ => repr (unlist value)⟩

deriving instance Repr for Fc.GHC.Tuple.Tuple2
deriving instance Repr for Fc.GHC.Prim.Base.Maybe
deriving instance Repr for Fc.GHC.Prim.Integer.Integer
deriving instance Repr for GrinVecElem, GrinVecCount, GrinLevity, GrinRep, GrinLiteral, GrinResultRep, GrinVar, GrinValue
deriving instance Repr for GrinForeignType, GrinForeignEffect, GrinForeignSignature, GrinForeignTarget, GrinForeignCall
deriving instance Repr for GrinEvalUpdate, GrinAltCon, GrinNodeTag, GrinNode, GrinExpr
deriving instance Repr for Unfolding

def same {α : Type} [Repr α] (left right : α) : Bool :=
  toString (repr left) == toString (repr right)

def key : GrinVar → String
  | .GrinVar name unique _ => toString (repr name) ++ toString unique

/-- The result and its free variables are those of Haskell. -/
def sameResult (env : Env) (expression : GrinExpr) (expected : GrinExpr × HsList GrinVar) : Bool :=
  match simplifyExpr env expression with
  | some (.«(,)» result free) =>
    same result expected.1
      && (Fc.Containers.varSetElements free).map (fun items => (unlist items).map key) == some ((unlist expected.2).map key)
  | none => false

def sameUnfoldings (functions : List GrinFunction) (expected : List (Fc.GHC.Prim.Base.Maybe Unfolding)) : Bool :=
  same (functions.map functionUnfolding) (expected.map some)

end Whole
