import Std.Data.TreeMap
import Std.Data.TreeSet
import Std.Data.TreeMap.Lemmas
import Std.Data.TreeSet.Lemmas

/-!
# The Haskell library functions that the generated code uses

This file is written by hand. It is part of the trusted base.
The translator replaces each name of a Haskell library with a name of this
namespace. The table is in `source/translator/exe/Lean/Names.hs`.

Each function keeps the argument order of its Haskell original.
Most definitions are one line, so that a reader can compare them with the
documentation of the Haskell function.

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

instance {α β : Type} [Ord α] [Ord β] [Std.TransOrd α] [Std.TransOrd β] :
    Std.TransOrd (α × β) :=
  inferInstanceAs (Std.TransCmp (compareLex (compareOn Prod.fst) (compareOn Prod.snd)))

/-! ## Maps -/

abbrev Text := String
abbrev ByteString := List UInt8
abbrev Map (α β : Type) [Ord α] := Std.TreeMap α β
abbrev Set (α : Type) [Ord α] := Std.TreeSet α

namespace Map
variable {α β : Type} [Ord α]
def empty : Map α β := ∅
def lookup (key : α) (map : Map α β) : Option β := map[key]?
def insert (key : α) (value : β) (map : Map α β) : Map α β := Std.TreeMap.insert map key value
def delete (key : α) (map : Map α β) : Map α β := Std.TreeMap.erase map key
def notMember (key : α) (map : Map α β) : Bool := !map.contains key
def member (key : α) (map : Map α β) : Bool := map.contains key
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

/-! ## Lists -/

def map {α β : Type} (f : α → β) (list : List α) : List β := List.map f list
def all {α : Type} (p : α → Bool) (list : List α) : Bool := List.all list p
def any {α : Type} (p : α → Bool) (list : List α) : Bool := List.any list p
def and (list : List Bool) : Bool := list.all id
def null {α : Type} (list : List α) : Bool := list.isEmpty
def length {α : Type} (list : List α) : Int := list.length
def elem {α : Type} [BEq α] (element : α) (list : List α) : Bool := list.any (fun other => element == other)
def notElem {α : Type} [BEq α] (element : α) (list : List α) : Bool := !elem element list
def concat {α : Type} (lists : List (List α)) : List α := lists.flatten
def take {α : Type} (count : Int) (list : List α) : List α := list.take count.toNat
def drop {α : Type} (count : Int) (list : List α) : List α := list.drop count.toNat
def zip {α β : Type} (left : List α) (right : List β) : List (α × β) := List.zip left right
def zipWith {α β γ : Type} (f : α → β → γ) (left : List α) (right : List β) : List γ := List.zipWith f left right
def foldr {α β : Type} (f : α → β → β) (start : β) (list : List α) : β := List.foldr f start list
def foldl' {α β : Type} (f : β → α → β) (start : β) (list : List α) : β := List.foldl f start list
def find {α : Type} (p : α → Bool) (list : List α) : Option α := List.find? p list

/-- `foldMap` on a list, for a monoid that `Append` and `EmptyCollection` give. -/
def foldMap {α β : Type} [Append β] [EmptyCollection β] (f : α → β) (list : List α) : β :=
  list.foldr (fun element rest => f element ++ rest) ∅

def concatMap {α β : Type} (f : α → List β) (list : List α) : List β := list.flatMap f

/-! ## Functions, `Maybe`, and text -/

def flip {α β γ : Type} (f : α → β → γ) (b : β) (a : α) : γ := f a b
def first {α β γ : Type} (f : α → β) (pair : α × γ) : β × γ := (f pair.1, pair.2)
def maybe {α β : Type} (nothing : β) (just : α → β) (value : Option α) : β :=
  match value with
  | none => nothing
  | some inner => just inner
def traverse {α β : Type} (f : α → Option β) (list : List α) : Option (List β) := list.mapM f
def «show» (number : Int) : List Char := (toString number).toList
def pack (string : List Char) : Text := String.ofList string

/-! ## Termination

A generated function can call itself on each element of a list, through
`foldMap` or `all`. These rules tell Lean that the element is in the list.
Lean has the same rules for `List.map`. They are theorems, so they do not
add to the trusted base. -/

@[wf_preprocess] theorem foldMap_wfParam {α β : Type} [Append β] [EmptyCollection β]
    {list : List α} {f : α → β} : foldMap f (wfParam list) = foldMap f list.attach.unattach := by
  simp [wfParam]

@[wf_preprocess] theorem foldMap_unattach {α β : Type} [Append β] [EmptyCollection β]
    {P : α → Prop} {list : List (Subtype P)} {f : α → β} :
    foldMap f list.unattach = foldMap (fun ⟨x, _h⟩ => binderNameHint x f <| f (wfParam x)) list := by
  simp only [foldMap, List.unattach, List.foldr_map]; rfl

@[wf_preprocess] theorem all_wfParam {α : Type} {list : List α} {p : α → Bool} :
    all p (wfParam list) = all p list.attach.unattach := by
  simp [wfParam]

@[wf_preprocess] theorem all_unattach {α : Type} {P : α → Prop} {list : List (Subtype P)}
    {p : α → Bool} :
    all p list.unattach = all (fun ⟨x, _h⟩ => binderNameHint x p <| p (wfParam x)) list := by
  simp only [all, List.unattach, List.all_map]; rfl

/-- Show that the argument of a recursive call is smaller. The argument is a
part of the pattern, or it is a field of an element of a list. -/
macro "hs_decreasing" : tactic =>
  `(tactic|
    first
    | (simp_wf; simp only [Prod.lex_def]; omega)
    | (simp_wf; omega)
    | (simp_wf
       have smaller := List.sizeOf_lt_of_mem ‹_ ∈ _›
       simp only [Prod.lex_def]
       omega)
    | (simp_wf
       rename_i element member
       have smaller := List.sizeOf_lt_of_mem member
       cases element
       simp only [Prod.lex_def] at *
       simp at *
       omega))

/-! ## Strongly connected components

The order of the result is the order of `Data.Graph` of `containers`: the
reverse topological order that two depth-first walks give. The number of
vertices bounds the depth of each walk. -/

inductive SCC (α : Type) where
  | AcyclicSCC : α → SCC α
  | CyclicSCC : List α → SCC α
  deriving Repr

/-- The vertices below a list of roots in post order, in front of `done`
reversed. The list `done` has the visited vertices, the last one first. -/
def postOrder (next : Nat → List Nat) : Nat → List Nat → List Nat × List Nat → List Nat × List Nat
  | 0, _, state => state
  | fuel + 1, roots, state =>
    roots.foldl (fun (seen, order) root =>
      if seen.contains root then (seen, order)
      else
        let (seen', order') := postOrder next fuel (next root) (root :: seen, order)
        (seen', root :: order')) state

/-- The preorder of the tree of each root, for the roots that no earlier
tree has. -/
def forest (next : Nat → List Nat) : Nat → List Nat → List Nat → List Nat × List (List Nat)
  | 0, _, seen => (seen, [])
  | fuel + 1, roots, seen =>
    let (seen', trees) := roots.foldl (fun (seen, trees) root =>
      if seen.contains root then (seen, trees)
      else
        let (seen', below) := forest next fuel (next root) (root :: seen)
        (seen', (root :: below.flatten) :: trees)) (seen, [])
    (seen', trees.reverse)

/-- `stronglyConnComp` of `Data.Graph`. -/
def stronglyConnComp {α κ : Type} [Ord κ] (nodes : List (α × κ × List κ)) : List (SCC α) :=
  let sorted := (nodes.mergeSort (fun left right => (compare left.2.1 right.2.1).isLE)).toArray
  let count := sorted.size
  let index (key : κ) : Option Nat :=
    (List.range count).find? (fun i => match sorted[i]? with
      | some node => (compare node.2.1 key).isEq
      | none => false)
  let edges (i : Nat) : List Nat := match sorted[i]? with
    | some node => node.2.2.filterMap index
    | none => []
  let back (i : Nat) : List Nat := (List.range count).flatMap (fun j => (edges j).filter (· == i) |>.map (fun _ => j))
  let back (i : Nat) : List Nat := (back i).reverse
  let order := (postOrder back (count + 1) (List.range count) ([], [])).2
  let trees := (forest edges (count + 1) order []).2
  trees.filterMap (fun tree => match tree with
    | [] => none
    | [i] => match sorted[i]? with
      | some node => some (if (edges i).contains i then .CyclicSCC [node.1] else .AcyclicSCC node.1)
      | none => none
    | _ => some (.CyclicSCC (tree.filterMap (fun i => sorted[i]?.map (·.1)))))

end Hs
