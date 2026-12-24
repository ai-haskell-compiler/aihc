import Compare.Check
import Grin.Run

/-!
# The comparison of the machine with the Haskell interpreter

`Runs.lean` has closed programs, and what the interpreter `Aihc.Grin.Interpret`
gives for the global `$result`. Each `#guard` runs the machine on the program.

The interpreter prints a result as text. For this, it evaluates each field of a
constructor. `render` does the same with the machine, so the comparison also
finds a difference in a thunk that the result reaches. A program with a runtime
error has no text.
-/

namespace Compare

open Grin Aihc.Grin.Syntax

/-- The operations on integers that the programs use. The programs have only
small numbers, so an overflow does not occur. -/
def primitive (name : String) (ws : List Val) (H : Heap) : Option (List Val × Heap) :=
  match ws with
  | [.lit (.GrinLitInt _ a), .lit (.GrinLitInt _ b)] =>
    let give (n : Int) := some ([.lit (.GrinLitInt .IntRep n)], H)
    match name with
    | "+#" => give (a + b)
    | "-#" => give (a - b)
    | "*#" => give (a * b)
    | "<#" => give (if a < b then 1 else 0)
    | "==#" => give (if a = b then 1 else 0)
    | _ => none
  | _ => none

/-- A program from its functions and its static nodes. The static nodes are the
first cells of the heap. -/
def program (functions : List GrinFunction) (globals : List (String × GrinNode)) : Program where
  functions f := (functions.find? (·.grinFunctionName == f)).map fun function =>
    (function.grinFunctionParameters, function.grinFunctionBody)
  globals name := (globals.findIdx? (·.1 == name)).map .loc
  prim := primitive

/-- The heap at the start. -/
def staticHeap (P : Program) (globals : List (String × GrinNode)) : Option Heap :=
  globals.mapM fun (_, node) => (values P Rho.empty node.grinNodeFields).map (storedCell node.grinNodeTag)

/-- `renderRawValueM`: evaluate a value and print it. `inner` is true for the
field of a constructor. -/
def render (P : Program) (inner : Bool) : Nat → Val → Heap → Option (String × Heap)
  | 0, _, _ => none
  | _, .lit (.GrinLitInt _ n), H => some (toString n, H)
  | _, .lit _, _ => none
  | depth + 1, .loc a, H =>
    match run P 100000 ⟨.force a, [], H⟩ with
    | .result [.loc b] H =>
      match H[b]? with
      | some (.node (.GrinConstructor name 0) fields) => do
        let (texts, H) ← fields.foldlM (init := ([], H)) fun (texts, H) field => do
          let (text, H) ← render P true depth field H
          pure (texts ++ [text], H)
        let text := " ".intercalate (name :: texts)
        pure (if inner && !fields.isEmpty then s!"({text})" else text, H)
      | some (.node (.GrinConstructor _ _) _) | some (.node (.GrinClosure _ _) _) => some ("<function>", H)
      | _ => none
    | _ => none

/-- The machine gives the text of the interpreter. -/
def sameRun (functions : List GrinFunction) (globals : List (String × GrinNode)) (expected : Option String) : Bool :=
  let P := program functions globals
  let actual := do
    let H ← staticHeap P globals
    let (text, _) ← render P false 100 (← P.globals "$result") H
    pure text
  actual == expected

end Compare
