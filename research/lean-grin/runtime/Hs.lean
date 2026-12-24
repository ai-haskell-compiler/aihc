import Hs.Graph
import Std.Data.TreeMap
import Std.Data.TreeSet

/-!
# The Haskell library functions that the generated code uses

This file is written by hand. It is part of the trusted base. It has only the
functions that the translator does not read from their Haskell source: the maps
and the sets of `containers`, and two functions on text. The table is in
`source/translator/exe/Lean/Names.hs`.

Differences from Haskell:

* `Int` and `Integer` are the unbounded `Int` of Lean.
* `Text` is `String`. The Haskell type `String` is `List Char`.
* `ByteString` is `List UInt8`.
* When a set gets an equal element, the element that stays can differ from
  Haskell. This matters only for elements that `==` does not separate.
-/

namespace Hs

/-! ## Order on pairs

Haskell compares a pair from left to right. Lean has this order as a
function, but not as an instance. -/

instance instOrdProd {α β : Type} [Ord α] [Ord β] : Ord (α × β) := lexOrd

/-! ## Maps -/

abbrev Text := String
abbrev ByteString := List UInt8
abbrev Map (α β : Type) [Ord α] := Std.TreeMap α β
abbrev Set (α : Type) [Ord α] := Std.TreeSet α

namespace Map
variable {α β : Type} [Ord α]
def lookup (key : α) (map : Map α β) : Option β := map[key]?
def insert (key : α) (value : β) (map : Map α β) : Map α β := Std.TreeMap.insert map key value
def delete (key : α) (map : Map α β) : Map α β := Std.TreeMap.erase map key
def notMember (key : α) (map : Map α β) : Bool := !map.contains key
def findWithDefault (value : β) (key : α) (map : Map α β) : β := map.getD key value
def filterWithKey (keep : α → β → Bool) (map : Map α β) : Map α β := Std.TreeMap.filter keep map
def toList (map : Map α β) : List (α × β) := Std.TreeMap.toList map
def fromList (entries : List (α × β)) : Map α β :=
  entries.foldl (fun map entry => insert entry.1 entry.2 map) ∅
end Map

/-! ## Sets -/

namespace Set
variable {α : Type} [Ord α]
def empty : Set α := ∅
def singleton (element : α) : Set α := Std.TreeSet.insert ∅ element
def insert (element : α) (set : Set α) : Set α := Std.TreeSet.insert set element
def delete (element : α) (set : Set α) : Set α := Std.TreeSet.erase set element
def member (element : α) (set : Set α) : Bool := set.contains element
def notMember (element : α) (set : Set α) : Bool := !set.contains element
def fromList (elements : List α) : Set α := elements.foldl (fun set element => insert element set) ∅
def toList (set : Set α) : List α := Std.TreeSet.toList set
def union (left right : Set α) : Set α := Union.union left right
def difference (left right : Set α) : Set α := Std.TreeSet.filter (fun element => !right.contains element) left
def intersection (left right : Set α) : Set α := Std.TreeSet.filter (fun element => right.contains element) left
def disjoint (left right : Set α) : Bool := left.toList.all (fun element => !right.contains element)
end Set

instance {α : Type} [Ord α] : Append (Set α) := ⟨Set.union⟩

/-! ## Text -/

def «show» (number : Int) : List Char := (toString number).toList
def pack (string : List Char) : Text := String.ofList string

/-! ## Strongly connected components

`stronglyConnComp` is opaque, so no theorem can use its definition. The theorems
are thus true for each function of this type. `Hs/Graph.lean` has the code that
runs in the tests. -/

@[implemented_by Graph.components]
opaque stronglyConnComp {α κ : Type} [Ord κ] (nodes : List (α × κ × List κ)) : List (SCC α)

end Hs
