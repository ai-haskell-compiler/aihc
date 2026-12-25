/-!
# The primitive types and the primitive operations of AIHC

`aihc-fc-lean` translates all code of the program, except the operations that
the compiler itself supplies. This file defines these operations. It is part of
the trusted base.

A machine integer has 64 bits, and it wraps. A state token is the memory: each
operation that changes a mutable array gives a new memory. The program uses each
state token one time, so this model gives the same results as the machine.
-/

set_option autoImplicit false

/-- A value that the program can ignore. `none` is an error. -/
abbrev Lazy (α : Type _) := Thunk (Option α)

@[inline] def Lazy.delay {α : Type _} (compute : Unit → Option α) : Lazy α := Thunk.mk compute

@[inline] def Lazy.force {α : Type _} (value : Lazy α) : Option α := Thunk.get value

namespace Primop

/-! ## Types -/

abbrev «Int#» := Int64
abbrev «Int32#» := Int32
abbrev «Word#» := UInt64
abbrev «Word8#» := UInt8
abbrev «Word64#» := UInt64
abbrev «Char#» := UInt32
abbrev «ByteArray#» := ByteArray

/-- The mutable arrays of the program. An array is a position in the memory. -/
structure Memory where
  arrays : Array ByteArray

inductive RealWorld
abbrev «State#» (_ : Type) := Memory
abbrev «MutableByteArray#» (_ : Type) := Nat

/-- An array of objects that does not change. -/
abbrev «Array#» (a : Type) := List a

/-- The program names this type, and no operation uses it. -/
abbrev «MutVar#» (_ _ : Type) := Nat

/-- The address of a byte in a literal. -/
structure «Addr#» where
  bytes : ByteArray
  offset : Int64

inductive «Tuple1#» (a : Type) where
  | «Tuple1#» (_ : a)

inductive «Tuple2#» (a b : Type) where
  | «Tuple2#» (_ : a) (_ : b)

/-- The bytes of a literal, with the zero at their end. -/
def addrBytes (bytes : List UInt8) : «Addr#» := ⟨⟨(bytes ++ [0]).toArray⟩, 0⟩

def addr (text : String) : «Addr#» := ⟨text.toUTF8.push 0, 0⟩

def tag (index : Nat) : «Int#» := Int64.ofNat index

def truth (condition : Bool) : «Int#» := if condition then 1 else 0

/-! ## Numbers -/

def «+#» (x y : «Int#») : «Int#» := x + y
def «-#» (x y : «Int#») : «Int#» := x - y
def «*#» (x y : «Int#») : «Int#» := x * y
def «==#» (x y : «Int#») : «Int#» := truth (x == y)
def «<#» (x y : «Int#») : «Int#» := truth (x < y)
def «<=#» (x y : «Int#») : «Int#» := truth (x ≤ y)
def «>#» (x y : «Int#») : «Int#» := truth (y < x)
def «>=#» (x y : «Int#») : «Int#» := truth (y ≤ x)
def «compareInt#» (x y : «Int#») : «Int#» := if x < y then -1 else if x = y then 0 else 1
def «negateInt#» (x : «Int#») : «Int#» := -x

/-- The quotient, rounded down. The program does not divide by zero. -/
def «divInt#» (x y : «Int#») : «Int#» := Int64.ofInt (x.toInt.fdiv y.toInt)

/-! The program shifts by less than 64 bits. -/

def «uncheckedIShiftL#» (x y : «Int#») : «Int#» := x <<< y
def «uncheckedIShiftRL#» (x y : «Int#») : «Int#» := (x.toUInt64 >>> y.toUInt64).toInt64
def «uncheckedShiftL#» (x : «Word#») (y : «Int#») : «Word#» := x <<< y.toUInt64
def «uncheckedIShiftRA#» (x y : «Int#») : «Int#» := x >>> y
def «plusInt32#» (x y : «Int32#») : «Int32#» := x + y
def «subInt32#» (x y : «Int32#») : «Int32#» := x - y

def «and#» (x y : «Word#») : «Word#» := x &&& y
def «or#» (x y : «Word#») : «Word#» := x ||| y
def «xor#» (x y : «Word#») : «Word#» := x ^^^ y
def «not#» (x : «Word#») : «Word#» := ~~~x
def «timesWord#» (x y : «Word#») : «Word#» := x * y
def «minusWord#» (x y : «Word#») : «Word#» := x - y
def «quotWord#» (x y : «Word#») : «Word#» := x / y
def «quotRemWord#» (x y : «Word#») : «Tuple2#» «Word#» «Word#» := .«Tuple2#» (x / y) (x % y)
def «eqWord#» (x y : «Word#») : «Int#» := truth (x == y)
def «neWord#» (x y : «Word#») : «Int#» := truth (x != y)
def «ltWord#» (x y : «Word#») : «Int#» := truth (x < y)
def «plusWord8#» (x y : «Word8#») : «Word8#» := x + y
def «subWord8#» (x y : «Word8#») : «Word8#» := x - y
def «plusWord64#» (x y : «Word64#») : «Word64#» := x + y
def «subWord64#» (x y : «Word64#») : «Word64#» := x - y
def «geChar#» (x y : «Char#») : «Int#» := truth (y ≤ x)

/-! ## Conversions -/

def «int2Word#» (x : «Int#») : «Word#» := x.toUInt64
def «word2Int#» (x : «Word#») : «Int#» := x.toInt64
def «int32ToInt#» (x : «Int32#») : «Int#» := x.toInt64
def «intToInt32#» (x : «Int#») : «Int32#» := x.toInt32
def «word8ToWord#» (x : «Word8#») : «Word#» := x.toUInt64
def «wordToWord8#» (x : «Word#») : «Word8#» := x.toUInt8
def «wordToWord64#» (x : «Word#») : «Word64#» := x
def «chr#» (x : «Int#») : «Char#» := x.toUInt64.toUInt32
def «ord#» (x : «Char#») : «Int#» := x.toUInt64.toInt64

/-! ## Addresses and arrays of bytes -/

def position (x : «Int#») : Nat := x.toInt.toNat

def byte (bytes : ByteArray) (index : Nat) : UInt8 := if h : index < bytes.size then bytes[index] else 0

def «indexWord8OffAddr#» (x : «Addr#») (index : «Int#») : «Word8#» := byte x.bytes (position (x.offset + index))
def «sizeofByteArray#» (x : «ByteArray#») : «Int#» := Int64.ofNat x.size

/-- The words of an array have the least significant byte first. -/
def «indexWordArray#» (x : «ByteArray#») (index : «Int#») : «Word#» :=
  (List.range 8).foldr (fun i word => word <<< 8 ||| (byte x (8 * position index + i)).toUInt64) 0

def compareFrom (x : ByteArray) (i : Nat) (y : ByteArray) (j : Nat) : Nat → «Int#»
  | 0 => 0
  | count + 1 =>
    if byte x i < byte y j then -1
    else if byte y j < byte x i then 1
    else compareFrom x (i + 1) y (j + 1) count

def «compareByteArrays#» (x : «ByteArray#») (i : «Int#») (y : «ByteArray#») (j count : «Int#») : «Int#» :=
  compareFrom x (position i) y (position j) (position count)

/-- The element at a position of an array of objects. A read behind the last
element is an error. -/
def «indexArray#» (a : Type) (x : «Array#» a) (index : «Int#») : Option («Tuple1#» a) :=
  (x[position index]?).map .«Tuple1#»

/-! ## Memory -/

def «realWorld#» : «State#» RealWorld := ⟨#[]⟩
def «touch#» (a s : Type) (_ : a) (state : «State#» s) : «State#» s := state

def Memory.read (state : Memory) (array : Nat) : ByteArray := (state.arrays[array]?).getD ⟨#[]⟩

def Memory.write (state : Memory) (array : Nat) (change : ByteArray → ByteArray) : Memory :=
  ⟨state.arrays.modify array change⟩

/-- A new array has zeros. A program must not use its bytes before a write. -/
def zeros (count : Nat) : ByteArray := ⟨Array.replicate count 0⟩

def «newByteArray#» (s : Type) (count : «Int#») (state : «State#» s) : «Tuple2#» («State#» s) («MutableByteArray#» s) :=
  .«Tuple2#» ⟨state.arrays.push (zeros (position count))⟩ state.arrays.size

def «getSizeofMutableByteArray#» (s : Type) (array : «MutableByteArray#» s) (state : «State#» s) : «Tuple2#» («State#» s) «Int#» :=
  .«Tuple2#» state (Int64.ofNat (state.read array).size)

def «writeWord8Array#» (s : Type) (array : «MutableByteArray#» s) (index : «Int#») (value : «Word8#») (state : «State#» s) : «State#» s :=
  state.write array (fun bytes => bytes.set! (position index) value)

/-- `count` bytes with the same value. -/
def «setByteArray#» (s : Type) (array : «MutableByteArray#» s) (start count value : «Int#») (state : «State#» s) : «State#» s :=
  state.write array (fun bytes =>
    (List.range (position count)).foldl (fun bytes i => bytes.set! (position start + i) value.toUInt64.toUInt8) bytes)

def «readWordArray#» (s : Type) (array : «MutableByteArray#» s) (index : «Int#») (state : «State#» s) : «Tuple2#» («State#» s) «Word#» :=
  .«Tuple2#» state («indexWordArray#» (state.read array) index)

def «writeWordArray#» (s : Type) (array : «MutableByteArray#» s) (index : «Int#») (value : «Word#») (state : «State#» s) : «State#» s :=
  state.write array (fun bytes =>
    (List.range 8).foldl (fun bytes i => bytes.set! (8 * position index + i) (value >>> (8 * i).toUInt64).toUInt8) bytes)

def «copyByteArray#» (s : Type) (source : «ByteArray#») (from' : «Int#») (target : «MutableByteArray#» s) (to count : «Int#») (state : «State#» s) : «State#» s :=
  state.write target (fun bytes => source.copySlice (position from') bytes (position to) (position count))

def «shrinkMutableByteArray#» (s : Type) (array : «MutableByteArray#» s) (count : «Int#») (state : «State#» s) : «State#» s :=
  state.write array (fun bytes => bytes.extract 0 (position count))

def «resizeMutableByteArray#» (s : Type) (array : «MutableByteArray#» s) (count : «Int#») (state : «State#» s) : «Tuple2#» («State#» s) («MutableByteArray#» s) :=
  let old := state.read array
  .«Tuple2#» ⟨state.arrays.push (old.extract 0 (position count) ++ zeros (position count - old.size))⟩ state.arrays.size

/-- The program does not change an array after this operation. -/
def «unsafeFreezeByteArray#» (s : Type) (array : «MutableByteArray#» s) (state : «State#» s) : «Tuple2#» («State#» s) «ByteArray#» :=
  .«Tuple2#» state (state.read array)

/-! ## Comparison of objects

The answer depends on the memory layout. `opaque` hides the answer from the
theorems, so a theorem holds for each answer. -/

/-- Compare two addresses. The type of the answer has the one fact that the
theorems can use: two objects at the same address are equal. The program does
not check this fact, so it is an assumption about the runtime system. -/
opaque sameAddress (a b : Type) (x : a) (y : b) : { answer : «Int#» // answer = 1 → HEq x y } :=
  ⟨0, fun impossible => absurd impossible (by decide)⟩

def «reallyUnsafePtrEquality#» (a b : Type) (x : a) (y : b) : «Int#» := (sameAddress a b x y).val

theorem equal_of_same_address {a : Type} {x y : a} (same : «reallyUnsafePtrEquality#» a a x y = 1) : x = y :=
  eq_of_heq ((sameAddress a a x y).property same)

opaque «eqAddr#» (_ _ : «Addr#») : «Int#» := 0

end Primop
