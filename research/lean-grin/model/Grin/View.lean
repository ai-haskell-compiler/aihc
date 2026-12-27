import Fc.Aihc.Grin.Syntax

/-!
# How the machine reads the data of the program

The generated code has the data types of the Haskell libraries. Two Haskell
values that are equal for `==` can be different values in Lean. For example, a
`Text` has an array and a position in the array. These functions give the
contents as a type of Lean. Two equal contents are then one value.
-/

namespace Fc.Containers

/-- The elements of a Haskell list. -/
def items {b : Type} : GHC.Types.«[]» b → List b
  | .«[]» => []
  | .«:» x rest => x :: items rest

def intValue : GHC.Types.Int → _root_.Int
  | .«I#» x => x.toInt

/-- The bytes from a position. -/
def bytesFrom (bytes : ByteArray) (start : Nat) : Nat → List UInt8
  | 0 => []
  | count + 1 => Primop.byte bytes start :: bytesFrom bytes (start + 1) count

def textBytes : Data.Text.Internal.Text → List UInt8
  | .Text bytes start length => bytesFrom bytes (Primop.position start) (Primop.position length)

def textLength : Data.Text.Internal.Text → _root_.Int
  | .Text _ _ length => length.toInt

end Fc.Containers

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-- The contents of a text: its bytes and its length. The length is only
important when a text is not correct: its length is negative. -/
abbrev Name := List UInt8 × Int

def nameOf (text : Data.Text.Internal.Text) : Name := (textBytes text, textLength text)

/-- The contents of a node tag. -/
inductive Tag where
  | con : Name → Int64 → Tag
  | closure : Name → GHC.Types.«[]» (GHC.Types.«[]» GrinRep) → Tag
  | thunk : Name → Tag

def tagOf : GrinNodeTag → Tag
  | .GrinConstructor constructor missing => .con (nameOf constructor) missing
  | .GrinClosure f shapes => .closure (nameOf f) shapes
  | .GrinThunk f => .thunk (nameOf f)

end Grin
