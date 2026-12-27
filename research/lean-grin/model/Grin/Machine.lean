import Grin.View

/-!
# A small abstract machine for GRIN

The syntax is the generated translation of `Aihc.Grin.Syntax`. The machine is
written by hand. It reads the names and the lists of the syntax with the
functions of `Grin.View`. Its reference is the Haskell interpreter,
`bin/aihc/compiler/grin/interpret/Aihc/Grin/Interpret.hs`. The name of the
Haskell function is in the comment of each group of rules.

A state has three parts: the control, the stack, and the heap.
A state without a step that is not a final result is a *stuck* state. The
interpreter reports a runtime error there.

The machine has rules only for the constructs that the study needs:
`GrinConstant`, `GrinBind`, `GrinStore`, `GrinEval`, `GrinFetch`, `GrinCall`,
`GrinPrimitiveCall`, and `GrinCase`. All other expressions are stuck. A
theorem about safe programs thus makes no claim about them.
`README.md` in this directory lists the differences from the interpreter.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-! ## Values and the heap -/

abbrev Addr := Nat

/-- A runtime value: a literal, or a pointer to a heap cell. -/
inductive Val where
  | lit : GrinLiteral → Val
  | loc : Addr → Val

/-- One heap cell. The Haskell name is in the comment. -/
inductive Cell where
  /-- `HeapValue (RuntimeNode tag fields)`: a constructor or a closure. -/
  | node : Tag → List Val → Cell
  /-- `HeapSuspended f arguments`: a thunk that no evaluation entered. -/
  | susp : Name → List Val → Cell
  /-- `HeapValue (RuntimeLocation a)`: an indirection. -/
  | ind : Addr → Cell
  /-- `HeapBlackhole`: a thunk whose evaluation is not complete. -/
  | blackhole : Cell
  /-- `HeapEntered`: a thunk that a single-entry evaluation used. -/
  | entered : Cell

/-- The heap. The address of a cell is its position. An allocation puts a cell
at the end. -/
abbrev Heap := List Cell

/-- `storedCell`: a thunk node becomes a suspended cell. -/
def storedCell (tag : Tag) (fields : List Val) : Cell :=
  match tag with
  | .thunk f => .susp f fields
  | _ => .node tag fields

/-! ## Environments -/

/-- The identity of a variable. The Haskell instances of `Eq` and `Ord` compare
the name and the unique, and ignore the runtime representation. -/
def key (x : GrinVar) : Name × Int := (nameOf (grinVarName x), intValue (grinVarUnique x))

/-- The values of the variables in scope. -/
abbrev Rho := Name × Int → Option Val

def Rho.empty : Rho := fun _ => none

def Rho.set (ρ : Rho) (x : GrinVar) (v : Val) : Rho :=
  fun k => if k = key x then some v else ρ k

/-- `Map.fromList (zip vars values) <> env`. The last of two equal binders has
the value. -/
def Rho.bind (ρ : Rho) : List GrinVar → List Val → Rho
  | x :: xs, v :: vs => (ρ.set x v).bind xs vs
  | _, _ => ρ

/-! ## The machine -/

/-- The parts of a program that do not change. -/
structure Program where
  /-- The parameters and the body of each function. -/
  functions : Name → Option (List GrinVar × GrinExpr)
  /-- The value of each global: a pointer to its static object. -/
  globals : Name → Option Val
  /-- A primitive operation. It can read and change the heap. -/
  prim : Name → List Val → Heap → Option (List Val × Heap)

/-- `materializeValue`: the runtime value of an operand. -/
def value (P : Program) (ρ : Rho) : GrinValue → Option Val
  | .GrinVarValue x => ρ (key x)
  | .GrinGlobalValue name => P.globals (nameOf name)
  | .GrinLitValue literal => some (.lit literal)

def values (P : Program) (ρ : Rho) : List GrinValue → Option (List Val)
  | [] => some []
  | v :: vs =>
    match value P ρ v, values P ρ vs with
    | some w, some ws => some (w :: ws)
    | _, _ => none

/-- What a stack frame does with a result. -/
inductive Frame where
  /-- The rest of a `GrinBind`: the binders, the body, and its environment. -/
  | bind : List GrinVar → GrinExpr → Rho → Frame
  /-- `ControlUpdate`: write the result into the thunk, then evaluate again. -/
  | update : Addr → Frame
  /-- The return of a single-entry evaluation. -/
  | single : Frame

abbrev Stack := List Frame

inductive Control where
  /-- Evaluate an expression in an environment. -/
  | run : Rho → GrinExpr → Control
  /-- Evaluate the cell at an address (`forceScheduledLocation`). -/
  | force : Addr → Control
  /-- Give a result to the top frame. -/
  | ret : List Val → Control

structure State where
  control : Control
  stack : Stack
  heap : Heap

/-- What a case sees of its scrutinee. -/
inductive Inspected where
  | lit : GrinLiteral → Inspected
  | node : Tag → List Val → Inspected

/-- `inspectCaseValue`: a pointer must point at a node. -/
def inspect (H : Heap) : Val → Option Inspected
  | .lit l => some (.lit l)
  | .loc a =>
    match H[a]? with
    | some (.node tag fields) => some (.node tag fields)
    | _ => none

/-- The operator `==` of the literals. It is the generated translation. -/
def sameLiteral (x y : GrinLiteral) : Bool :=
  match «$fEqGrinLiteral$c==» x y with
  | some .True => true
  | _ => false

/-- `matchAlt`: the values for the binders of a matching alternative. -/
def matchAlt (w : Val) (i : Inspected) (alternative : GrinAlt) : Option (List Val) :=
  match grinAltCon alternative, i with
  | .GrinDefaultAlt, _ => some ((items (grinAltBinders alternative)).map fun _ => w)
  | .GrinLitAlt expected, .lit actual =>
    if sameLiteral expected actual then some [] else none
  | .GrinDataAlt expected _, .node (.con actual missing) fields =>
    if nameOf expected = actual ∧ missing = 0 ∧ fields.length = (items (grinAltBinders alternative)).length then some fields else none
  | _, _ => none

/-- `matchScheduledAlternative`: the first alternative that matches. -/
def select (w : Val) (i : Inspected) : List GrinAlt → Option (GrinAlt × List Val)
  | [] => none
  | alternative :: rest =>
    match matchAlt w i alternative with
    | some fields => some (alternative, fields)
    | none => select w i rest

/-- One step of the machine. -/
inductive Step (P : Program) : State → State → Prop where
  -- `evalScheduledExpr`
  | constant : values P ρ (items vs) = some ws →
      Step P ⟨.run ρ (.GrinConstant vs), K, H⟩ ⟨.ret ws, K, H⟩
  | bind :
      Step P ⟨.run ρ (.GrinBind xs e body), K, H⟩ ⟨.run ρ e, .bind (items xs) body ρ :: K, H⟩
  | bound : xs.length = ws.length →
      Step P ⟨.ret ws, .bind xs body ρ :: K, H⟩ ⟨.run (ρ.bind xs ws) body, K, H⟩
  | store : values P ρ (items (grinNodeFields node)) = some ws →
      Step P ⟨.run ρ (.GrinStore node), K, H⟩
        ⟨.ret [.loc H.length], K, H ++ [storedCell (tagOf (grinNodeTag node)) ws]⟩
  | fetch : value P ρ v = some (.loc a) → H[a]? = some (storedCell (tagOf tag) ws) →
      Step P ⟨.run ρ (.GrinFetch tag v), K, H⟩ ⟨.ret ws, K, H⟩
  | call : values P ρ (items vs) = some ws → P.functions (nameOf f) = some (parameters, body) →
      parameters.length = ws.length →
      Step P ⟨.run ρ (.GrinCall rep f vs), K, H⟩ ⟨.run (Rho.empty.bind parameters ws) body, K, H⟩
  | prim : values P ρ (items vs) = some ws → P.prim (nameOf name) ws H = some (rs, H') →
      Step P ⟨.run ρ (.GrinPrimitiveCall rep name vs), K, H⟩ ⟨.ret rs, K, H'⟩
  | case : value P ρ v = some w → inspect H w = some i →
      select w i (items alternatives) = some (alternative, fields) →
      Step P ⟨.run ρ (.GrinCase v binder alternatives), K, H⟩
        ⟨.run ((ρ.set binder w).bind (items (grinAltBinders alternative)) fields) (grinAltRhs alternative), K, H⟩
  -- `GrinEval`, for a literal and for a pointer
  | evalLit : value P ρ v = some (.lit l) →
      Step P ⟨.run ρ (.GrinEval mode rep v), K, H⟩ ⟨.ret [.lit l], K, H⟩
  | eval : value P ρ v = some (.loc a) →
      Step P ⟨.run ρ (.GrinEval .EvalUpdate rep v), K, H⟩ ⟨.force a, K, H⟩
  -- `forceScheduledLocation`
  | forceNode : H[a]? = some (.node tag ws) →
      Step P ⟨.force a, K, H⟩ ⟨.ret [.loc a], K, H⟩
  | forceInd : H[a]? = some (.ind b) →
      Step P ⟨.force a, K, H⟩ ⟨.force b, K, H⟩
  | forceThunk : H[a]? = some (.susp f ws) → P.functions f = some (parameters, body) →
      parameters.length = ws.length →
      Step P ⟨.force a, K, H⟩
        ⟨.run (Rho.empty.bind parameters ws) body, .update a :: K, H.set a .blackhole⟩
  | update : H[a]? = some .blackhole →
      Step P ⟨.ret [.loc b], .update a :: K, H⟩ ⟨.force a, K, H.set a (.ind b)⟩
  -- `forceSingleEntryValue`
  | singleOther : value P ρ v = some (.loc a) → H[a]? = some c → (∀ f ws, c ≠ .susp f ws) →
      Step P ⟨.run ρ (.GrinEval .EvalSingleEntry rep v), K, H⟩ ⟨.force a, K, H⟩
  | singleThunk : value P ρ v = some (.loc a) → H[a]? = some (.susp f ws) →
      P.functions f = some (parameters, body) → parameters.length = ws.length →
      Step P ⟨.run ρ (.GrinEval .EvalSingleEntry rep v), K, H⟩
        ⟨.run (Rho.empty.bind parameters ws) body, .single :: K, H.set a .entered⟩
  | singleLoc : H[a]? = some (.node tag ws) →
      Step P ⟨.ret [.loc a], .single :: K, H⟩ ⟨.ret [.loc a], K, H⟩
  | singleLit : Step P ⟨.ret [.lit l], .single :: K, H⟩ ⟨.ret [.lit l], K, H⟩

/-- Zero or more steps. -/
inductive Steps (P : Program) : State → State → Prop where
  | refl : Steps P s s
  | step : Step P s t → Steps P t u → Steps P s u

/-- A final state: a result and an empty stack. -/
def Final (s : State) : Prop := ∃ ws H, s = ⟨.ret ws, [], H⟩

/-- A state with a runtime error: it is not final and it has no step. -/
def Stuck (P : Program) (s : State) : Prop := ¬Final s ∧ ∀ t, ¬Step P s t

/-! ## Observable behavior -/

/-- The evaluation of an expression ends with a result and a heap. -/
def Runs (P : Program) (ρ : Rho) (e : GrinExpr) (H : Heap) (ws : List Val) (H' : Heap) : Prop :=
  Steps P ⟨.run ρ e, [], H⟩ ⟨.ret ws, [], H'⟩

/-- The evaluation of an expression never gets to a runtime error. It ends
with a result, or it runs for ever. -/
def Safe (P : Program) (ρ : Rho) (e : GrinExpr) (H : Heap) : Prop :=
  ∀ s, Steps P ⟨.run ρ e, [], H⟩ s → ¬Stuck P s

end Grin
