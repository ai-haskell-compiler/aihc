import Grin.Run
import Grin.Executable
import Grin.Simplify

/-!
# Worked examples

The first part runs the machine on small programs. The second part shows the
rule for `eval`: where it applies, where it does not apply, and what goes
wrong without its conditions. The results of the simplifier come from the
generated function.

`#guard` runs a test when Lean compiles this file. A test is not a proof.
-/

namespace Examples

open Grin Aihc.Grin.Syntax Aihc.Grin.Simplify

/-! ## Notation -/

def lifted : GrinRep := .BoxedRep .Lifted

/-- A lifted variable. -/
def var (name : String) : GrinVar := ⟨name, 0, lifted⟩

/-- The operand that names a lifted variable. -/
def use (name : String) : GrinValue := .GrinVarValue (var name)

def int (n : Int) : GrinValue := .GrinLitValue (.GrinLitInt .IntRep n)

/-- The node of the constructor `Box`. -/
def box (v : GrinValue) : GrinNode := ⟨.GrinConstructor "Box" 0, [v]⟩

def thunk (f : String) (fields : List GrinValue) : GrinNode := ⟨.GrinThunk ⟨f⟩, fields⟩

def eval (v : GrinValue) : GrinExpr := .GrinEval .EvalUpdate lifted v

/-- `name <- e; body` -/
def bind (name : String) (e body : GrinExpr) : GrinExpr := .GrinBind [var name] e body

/-- A program with one function, `$box`. It allocates a box around its
parameter. The program has no globals. -/
def program : Program where
  functions f :=
    if f.unFunctionName = "$box" then some ([var "x"], .GrinStore (box (use "x")))
    else if f.unFunctionName = "$loop" then some ([], .GrinCall (.ResultRep lifted) ⟨"$loop"⟩ [])
    else none
  globals _ := none
  prim _ _ _ := none

def show' (outcome : Outcome) : String :=
  match outcome with
  | .result ws H => s!"result {repr ws} heap {repr H}"
  | .error _ => "error"
  | .outOfFuel => "no result"

def same (left right : Outcome) : Bool := show' left == show' right

/-- Run an expression with an empty stack. -/
def runIn (ρ : Rho) (H : Heap) (e : GrinExpr) : Outcome := run program 100 ⟨.run ρ e, [], H⟩

def one : Val := .lit (.GrinLitInt .IntRep 1)

def node : Cell := .node (.GrinConstructor "Box" 0) [one]

/-- The variable `p` points at an address. -/
def pointing (a : Addr) : Rho := Rho.empty.set (var "p") (.loc a)

/-! ## The machine -/

/-- The evaluation of a pointer at a node, as a derivation in the relation.
It takes two steps and gives the same pointer. -/
example : Steps program ⟨.run (pointing 0) (eval (use "p")), [], [node]⟩ ⟨.ret [.loc 0], [], [node]⟩ :=
  .step (.eval rfl) (.step (.forceNode rfl) .refl)

/-- The evaluation of a thunk. The body of `$box` allocates cell 1. The thunk
becomes an indirection to it, and the result is the new cell. -/
example :
    Steps program ⟨.force 0, [], [.susp ⟨"$box"⟩ [one]]⟩ ⟨.ret [.loc 1], [], [.ind 1, node]⟩ :=
  .step (.forceThunk rfl rfl rfl) <|
  .step (.store rfl) <|
  .step (.update rfl) <|
  .step (.forceInd rfl) <|
  .step (.forceNode rfl) .refl

-- A chain of two indirections: the result is the last cell.
#guard same (runIn (pointing 0) [.ind 1, .ind 2, node] (eval (use "p")))
  (.result [.loc 2] [.ind 1, .ind 2, node])

-- A pointer at a blackhole is a runtime error: the thunk needs its own value.
#guard same (runIn (pointing 0) [.blackhole] (eval (use "p"))) (.error ⟨.force 0, [], []⟩)

-- An indirection to itself has no result, and it is not an error.
#guard same (runIn (pointing 0) [.ind 0] (eval (use "p"))) .outOfFuel

-- An address outside of the heap is a runtime error.
#guard same (runIn (pointing 7) [node] (eval (use "p"))) (.error ⟨.force 7, [], []⟩)

-- A fetch does not follow an indirection.
#guard same (runIn (pointing 0) [.ind 1, node] (.GrinFetch (.GrinConstructor "Box" 0) (use "p")))
  (.error ⟨.force 0, [], []⟩)

/-! ## The rule -/

def noFacts : Env where
  envFunctions := .empty
  envUnfoldings := .empty
  envConstructors := .empty
  envStatics := .empty
  envKnown := .empty
  envEvaluated := .empty
  envPointers := .empty
  envPointerVars := .empty
  envBoxWorkers := .empty
  envDiverging := .empty
  envUniqueOffset := 1

/-- The result of the generated simplifier. -/
def simplified (env : Env) (e : GrinExpr) : Option String :=
  (simplifyExpr env e).map fun (e', _) => toString (repr e')

def gives (env : Env) (e e' : GrinExpr) : Bool := simplified env e == some (toString (repr e'))

/-- The facts after an evaluation gave `p`. -/
def evaluatedP : Env := evaluated (var "p") noFacts

/-- The facts after a store gave `p`. -/
def knownP (n : GrinNode) : Env := know (var "p") n noFacts

-- The rule applies to a variable that an evaluation gave.
#guard gives evaluatedP (eval (use "p")) (.GrinConstant [use "p"])

-- The rule applies to a pointer at a known constructor or closure.
#guard gives (knownP (box (int 1))) (eval (use "p")) (.GrinConstant [use "p"])
#guard gives (knownP ⟨.GrinClosure ⟨"$box"⟩ [[lifted]], []⟩) (eval (use "p")) (.GrinConstant [use "p"])

-- The rule does not apply without a fact, or to a thunk.
#guard gives noFacts (eval (use "p")) (eval (use "p"))
#guard gives (knownP (thunk "$box" [int 1])) (eval (use "p")) (eval (use "p"))

-- The rule does not apply to a literal, although this would be correct.
#guard gives evaluatedP (eval (int 1)) (eval (int 1))

-- The rule does not apply to an unlifted result.
#guard gives evaluatedP (.GrinEval .EvalUpdate .IntRep (use "p")) (.GrinEval .EvalUpdate .IntRep (use "p"))

/-- `a <- eval p; b <- eval a; store (Box b)`. The simplifier removes the
second evaluation. A copy of `a` takes its place. -/
def twice : GrinExpr := bind "a" (eval (use "p")) (bind "b" (eval (use "a")) (.GrinStore (box (use "b"))))

def once : GrinExpr :=
  bind "a" (eval (use "p")) (bind "b" (.GrinConstant [use "a"]) (.GrinStore (box (use "b"))))

#guard gives noFacts twice once

-- The two give the same result and the same heap, also when `p` is a thunk or
-- an indirection.
#guard same (runIn (pointing 0) [node] twice) (runIn (pointing 0) [node] once)
#guard same (runIn (pointing 0) [.susp ⟨"$box"⟩ [one]] twice) (runIn (pointing 0) [.susp ⟨"$box"⟩ [one]] once)
#guard same (runIn (pointing 0) [.ind 1, .ind 2, node] twice) (runIn (pointing 0) [.ind 1, .ind 2, node] once)

-- When `p` is an error, the two are errors.
#guard same (runIn (pointing 0) [.blackhole] twice) (runIn (pointing 0) [.blackhole] once)

/-! ## The theorem on a program

The premises of the theorem hold for real code. The program evaluates `p`, and
then evaluates the result again before a call. -/

/-- `a <- eval p; b <- eval a; $box b` -/
def callTwice : GrinExpr :=
  bind "a" (eval (use "p")) (bind "b" (eval (use "a")) (.GrinCall (.ResultRep lifted) ⟨"$box"⟩ [use "b"]))

def callOnce : GrinExpr :=
  bind "a" (eval (use "p")) (bind "b" (.GrinConstant [use "a"]) (.GrinCall (.ResultRep lifted) ⟨"$box"⟩ [use "b"]))

#guard gives noFacts callTwice callOnce

theorem callTwice_straight : Straight (fun _ => True) [("p", 0)] callTwice :=
  .bind (.eval (by simp [use, var, ValueIn, key])) (by simp [Fresh, var, key]) <|
  .bind (.eval (by simp [use, var, ValueIn, key, Scope.add])) (by simp [Fresh, var, key, Scope.add]) <|
  .call trivial (by simp [use, var, ValueIn, key, Scope.add])

/-- For each heap and each value of `p`, the simplified code has the behavior
of the source. -/
example (ρ : Rho) (H : Heap) (safe : Safe program ρ callTwice H) :
    ∃ e' fv, simplifyExpr noFacts callTwice = some (e', fv) ∧ Safe program ρ e' H ∧
      ∀ ws H', Runs program ρ callTwice H ws H' ↔ Runs program ρ e' H ws H' := by
  obtain ⟨e', fv, result, _, correct⟩ :=
    simplifyExpr_correct (P := program) (by intro _ _ _ _ _ h; simp [program] at h) callTwice_straight noFacts
      (fun _ _ => ⟨by simp [noFacts], by simp [noFacts]⟩)
      ⟨by simp [noFacts], by simp [noFacts]⟩
  have refines := correct ρ H ⟨by simp [noFacts], by simp [noFacts], by simp [noFacts]⟩
  exact ⟨e', fv, result, refines.safe safe, fun _ _ => refines.results safe⟩

/-! ## Without the conditions

Each example breaks one precondition of the theorems. The source and the
target then have different results. -/

-- The fact about `p` is false: it points at an indirection. The evaluation
-- gives cell 1, but the constant gives cell 0.
#guard same (runIn (pointing 0) [.ind 1, node] (eval (use "p"))) (.result [.loc 1] [.ind 1, node])
#guard same (runIn (pointing 0) [.ind 1, node] (.GrinConstant [use "p"])) (.result [.loc 0] [.ind 1, node])

/-- `q <- store (Box x); x <- constant 2; fetch Box q`. The second bind uses
the name `x` again. The simplifier replaces the fetch with `x`, which is now
the other `x`. GRIN needs a new name for each binder. The program
`tests/driver/programs/reused-binder.yaml` shows the same result in Haskell. -/
def shadowed : GrinExpr :=
  .GrinBind [var "q"] (.GrinStore (box (use "x")))
    (.GrinBind [var "x"] (.GrinConstant [int 2]) (.GrinFetch (.GrinConstructor "Box" 0) (use "q")))

def withX : Rho := Rho.empty.set (var "x") one

#guard same (runIn withX [] shadowed) (.result [one] [node])
#guard match simplifyExpr noFacts shadowed with
  | some (e, _) => same (runIn withX [] e) (.result [.lit (.GrinLitInt .IntRep 2)] [])
  | none => false

-- The same store is not in the result: `simplifyExpr` removes a store without
-- a use. The heaps of the source and the target thus differ. The theorem about
-- straight-line code has no stores for this reason.
#guard gives noFacts (bind "q" (.GrinStore (box (int 1))) (.GrinConstant [int 2])) (.GrinConstant [int 2])

end Examples
