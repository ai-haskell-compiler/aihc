import Primop
import Fc.GHC.Arr
import Fc.GHC.Ix
import Fc.GHC.Tuple
import Fc.GHC.Types

/-!
# The two functions that make an array

The code of `GHC.Arr` writes the elements to a mutable array inside `runST`, and
then freezes the array. From the outside, both functions are pure. Here, an
array is a list. The checks of the bounds are the translated Haskell functions.
-/

open Fc.GHC.Types Fc.GHC.Tuple

/-- The elements of the list, up to the size of the array. If the list is too
short, a read of a missing element is an error. -/
def Fc.GHC.Arr.listArray (i e : Type) (dIx : Fc.GHC.Ix.«$Dict$Ix» i) (bounds : Tuple2 i i) (items : «[]» e) :
    Option (Fc.GHC.Arr.Array i e) :=
  match bounds with
  | .«(,)» lower upper =>
    (Fc.GHC.Arr.safeRangeSize i dIx bounds).map fun size =>
      match size with
      | .«I#» count => .Array lower upper size (first (Primop.position count) items)
where
  first : Nat → «[]» e → List e
  | count + 1, .«:» item rest => item :: first count rest
  | _, _ => []

/-- Each element starts with `initial`. The updates change it from the first to
the last. -/
def Fc.GHC.Arr.accumArray (i e a : Type) (dIx : Fc.GHC.Ix.«$Dict$Ix» i) (combine : e → Option (a → Option e))
    (initial : e) (bounds : Tuple2 i i) (updates : «[]» (Tuple2 i a)) : Option (Fc.GHC.Arr.Array i e) := do
  let .«(,)» lower upper := bounds
  let size ← Fc.GHC.Arr.safeRangeSize i dIx bounds
  let .«I#» count := size
  let elements ← change size updates (List.replicate (Primop.position count) initial)
  some (.Array lower upper size elements)
where
  change (size : Fc.GHC.Types.Int) : «[]» (Tuple2 i a) → List e → Option (List e)
  | .«[]», elements => some elements
  | .«:» (.«(,)» index value) rest, elements => do
    let .«I#» place ← Fc.GHC.Arr.safeIndex i dIx bounds size index
    let old ← elements[Primop.position place]?
    let new ← (← combine old) value
    change size rest (elements.set (Primop.position place) new)
