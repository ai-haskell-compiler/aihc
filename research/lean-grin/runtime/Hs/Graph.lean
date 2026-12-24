/-!
# Strongly connected components, for the tests

Only the comparison with Haskell runs this code. `Hs.lean` hides it from the
theorems, so an error here cannot make a theorem false.

The order of the result is the order of `Data.Graph` of `containers`: the
reverse topological order that two depth-first walks give. The number of
vertices bounds the depth of each walk.
-/

namespace Hs

inductive SCC (α : Type) where
  | AcyclicSCC : α → SCC α
  | CyclicSCC : List α → SCC α
  deriving Repr

namespace Graph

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
def components {α κ : Type} [Ord κ] (nodes : List (α × κ × List κ)) : List (SCC α) :=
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

end Graph
end Hs
