import Whole.Check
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

namespace Whole

open Grin Fc.Containers Fc.Aihc.Grin.Syntax

deriving instance Repr for Tag, Val, Cell

/-- The operations on integers that the programs use. The programs have only
small numbers, so an overflow does not occur. -/
def primitive (name : Name) (ws : List Val) (H : Heap) : Option (List Val × Heap) :=
  match ws with
  | [.lit (.GrinLitInt _ (.IS a)), .lit (.GrinLitInt _ (.IS b))] =>
    let give (n : Int64) := some ([.lit (.GrinLitInt .IntRep (.IS n))], H)
    if name = nameOf "+#" then give (a + b)
    else if name = nameOf "-#" then give (a - b)
    else if name = nameOf "*#" then give (a * b)
    else if name = nameOf "<#" then give (if a < b then 1 else 0)
    else if name = nameOf "==#" then give (if a = b then 1 else 0)
    else none
  | _ => none

/-- A program from its functions and its static nodes. The static nodes are the
first cells of the heap. -/
def program (functions : List GrinFunction) (globals : List (Pair Text GrinNode)) : Program where
  functions f := (functions.find? (fun function => nameOf (grinFunctionName function) == f)).map fun function =>
    (items (grinFunctionParameters function), grinFunctionBody function)
  globals name := (globals.findIdx? (fun | .«(,)» global _ => nameOf global == name)).map .loc
  prim := primitive

/-- The heap at the start. -/
def staticHeap (P : Program) (globals : List (Pair Text GrinNode)) : Option Heap :=
  globals.mapM fun | .«(,)» _ node => (values P Rho.empty (items (grinNodeFields node))).map (storedCell (tagOf (grinNodeTag node)))

/-- The characters of a name. -/
def showName (name : Name) : String := String.fromUTF8! ⟨name.1.toArray⟩

/-- `renderRawValueM`: evaluate a value and print it. `inner` is true for the
field of a constructor. -/
def render (P : Program) (inner : Bool) : Nat → Val → Heap → Option (String × Heap)
  | 0, _, _ => none
  | _, .lit (.GrinLitInt _ (.IS n)), H => some (toString n, H)
  | _, .lit _, _ => none
  | depth + 1, .loc a, H =>
    match run P 100000 ⟨.force a, [], H⟩ with
    | .result [.loc b] H =>
      match H[b]? with
      | some (.node (.con name 0) fields) => do
        let (texts, H) ← fields.foldlM (init := ([], H)) fun (texts, H) field => do
          let (text, H) ← render P true depth field H
          pure (texts ++ [text], H)
        let text := " ".intercalate (showName name :: texts)
        pure (if inner && !fields.isEmpty then s!"({text})" else text, H)
      | some (.node (.con _ _) _) | some (.node (.closure _ _) _) => some ("<function>", H)
      | _ => none
    | _ => none

/-- The machine gives the text of the interpreter. -/
def sameRun (functions : List GrinFunction) (globals : HsList (Pair Text GrinNode)) (expected : Fc.GHC.Prim.Base.Maybe Text) : Bool :=
  let P := program functions (items globals)
  let actual := do
    let H ← staticHeap P (items globals)
    let (text, _) ← render P false 100 (← P.globals (nameOf "$result")) H
    pure text
  match actual, expected with
  | some actual, .Just expected => actual == showName (nameOf expected)
  | none, .Nothing => true
  | _, _ => false

end Whole
