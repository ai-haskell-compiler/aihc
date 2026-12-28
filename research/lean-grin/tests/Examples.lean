import Grin.Run
import Grin.Executable
import Whole.Run
import Grin.WholeProgram

/-!
# Worked examples

The first part runs the machine on small programs. The second part shows the
rule for `eval`: where it applies, where it does not apply, and what goes
wrong without its conditions. The results of the simplifier come from the
generated function.

`#guard` runs a test when Lean compiles this file. A test is not a proof.
-/

namespace Examples

open Grin Whole Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Simplify

/-! ## Notation -/

def lifted : GrinRep := .BoxedRep .Lifted

/-- A lifted variable. -/
def var (name : String) : GrinVar := ⟨name, 0, lifted⟩

/-- The operand that names a lifted variable. -/
def use (name : String) : GrinValue := .GrinVarValue (var name)

def int (n : Int64) : GrinValue := .GrinLitValue (.GrinLitInt .IntRep (.IS n))

/-- The node of the constructor `Box`. -/
def box (v : GrinValue) : GrinNode := ⟨.GrinConstructor "Box" 0, list [v]⟩

def thunk (f : String) (fields : List GrinValue) : GrinNode := ⟨.GrinThunk (text f), list fields⟩

def eval (v : GrinValue) : GrinExpr := .GrinEval .EvalUpdate lifted v

/-- `name <- e; body` -/
def bind (name : String) (e body : GrinExpr) : GrinExpr := .GrinBind (list [var name]) e body

/-- A program with one function, `$box`. It allocates a box around its
parameter. The program has no globals. -/
def program : Program where
  functions f :=
    if f = nameOf "$box" then some ([var "x"], .GrinStore (box (use "x")))
    else if f = nameOf "$loop" then some ([], .GrinCall (.ResultRep lifted) (text "$loop") (list []))
    else none
  globals _ := none
  prim _ _ _ := none

def print (outcome : Outcome) : String :=
  match outcome with
  | .result ws H => s!"result {repr ws} heap {repr H}"
  | .error _ => "error"
  | .outOfFuel => "no result"

def same (left right : Outcome) : Bool := print left == print right

/-- Run an expression with an empty stack. -/
def runIn (ρ : Rho) (H : Heap) (e : GrinExpr) : Outcome := run program 100 ⟨.run ρ e, [], H⟩

def one : Val := .lit (.GrinLitInt .IntRep (.IS 1))

/-- The tag of a constructor. -/
def tag (name : String) : Tag := .con (nameOf name) 0

def node : Cell := .node (tag "Box") [one]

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
    Steps program ⟨.force 0, [], [.susp (nameOf "$box") [one]]⟩ ⟨.ret [.loc 1], [], [.ind 1, node]⟩ :=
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

def noFacts : Env := .Env .Tip .Tip .Tip .Tip .Tip .Tip .Tip .Tip .Tip .Tip 1

instance : Inhabited Env := ⟨noFacts⟩

/-- The result of the generated simplifier. -/
def simplified (env : Env) (e : GrinExpr) : Option String :=
  (simplifyExpr env e).map fun | .«(,)» e' _ => toString (repr e')

def gives (env : Env) (e e' : GrinExpr) : Bool := simplified env e == some (toString (repr e'))

/-- The facts after an evaluation gave `p`. -/
def evaluatedP : Env := (evaluated (var "p") noFacts).get!

/-- The facts after a store gave `p`. -/
def knownP (n : GrinNode) : Env := (know (var "p") n noFacts).get!

-- The rule applies to a variable that an evaluation gave.
#guard gives evaluatedP (eval (use "p")) (.GrinConstant (list [use "p"]))

-- The rule applies to a pointer at a known constructor or closure.
#guard gives (knownP (box (int 1))) (eval (use "p")) (.GrinConstant (list [use "p"]))
#guard gives (knownP ⟨.GrinClosure (text "$box") (list [list [lifted]]), list []⟩) (eval (use "p")) (.GrinConstant (list [use "p"]))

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
  bind "a" (eval (use "p")) (bind "b" (.GrinConstant (list [use "a"])) (.GrinStore (box (use "b"))))

#guard gives noFacts twice once

-- The two give the same result and the same heap, also when `p` is a thunk or
-- an indirection.
#guard same (runIn (pointing 0) [node] twice) (runIn (pointing 0) [node] once)
#guard same (runIn (pointing 0) [.susp (nameOf "$box") [one]] twice) (runIn (pointing 0) [.susp (nameOf "$box") [one]] once)
#guard same (runIn (pointing 0) [.ind 1, .ind 2, node] twice) (runIn (pointing 0) [.ind 1, .ind 2, node] once)

-- When `p` is an error, the two are errors.
#guard same (runIn (pointing 0) [.blackhole] twice) (runIn (pointing 0) [.blackhole] once)

/-! ## The theorem on a program

The premises of the theorem hold for real code. The program evaluates `p`, and
then evaluates the result again before a call. -/

/-- `a <- eval p; b <- eval a; $box b` -/
def callTwice : GrinExpr :=
  bind "a" (eval (use "p")) (bind "b" (eval (use "a")) (.GrinCall (.ResultRep lifted) (text "$box") (list [use "b"])))

def callOnce : GrinExpr :=
  bind "a" (eval (use "p")) (bind "b" (.GrinConstant (list [use "a"])) (.GrinCall (.ResultRep lifted) (text "$box") (list [use "b"])))

#guard gives noFacts callTwice callOnce

/-- This program has no primitive operation, so the two assumptions about them
are true. -/
theorem program_keeps : program.PrimsKeepNodes := by
  intro _ _ _ _ _ h; simp [program] at h

theorem program_respects : program.PrimsRespect := by
  intro _ _ _ _ _ _ _ _ _ _ h; simp [program] at h

/-- The two assumptions are also true for the operations on integers that
`Whole/Run.lean` uses. -/
theorem primitive_result (h : Whole.primitive name ws H = some (rs, H₁)) :
    ∃ r a r' b n, ws = [.lit (.GrinLitInt r (.IS a)), .lit (.GrinLitInt r' (.IS b))] ∧
      rs = [.lit (.GrinLitInt .IntRep (.IS n))] ∧ H₁ = H := by
  unfold Whole.primitive at h
  split at h
  · dsimp only at h
    repeat' split at h
    all_goals first | (cases h; exact ⟨_, _, _, _, _, rfl, rfl, rfl⟩) | cases h
  · cases h

theorem integers_keep (functions) (globals) : (Whole.program functions globals).PrimsKeepNodes := by
  intro _ _ _ _ _ h
  obtain ⟨_, _, _, _, _, _, _, rfl⟩ := primitive_result h
  exact .refl _

theorem integers_respect (functions) (globals) : (Whole.program functions globals).PrimsRespect := by
  intro R H H' name ws ws' rs H₁ heap values h
  obtain ⟨r, a, r', b, n, rfl, rfl, rfl⟩ := primitive_result h
  match ws', values with
  | [.lit _, .lit _], ⟨rfl, rfl, _⟩ =>
    refine ⟨R, [.lit (.GrinLitInt .IntRep (.IS n))], H', ?_, .refl R, heap, rfl, trivial⟩
    simp only [Whole.program, Whole.primitive] at h ⊢
    repeat' split at h
    all_goals first | (cases h; simp_all; done) | cases h

/-- The scope that has the variable `p`. -/
theorem noFacts_initial : Initial noFacts where
  tables := ⟨.empty, .empty, .empty⟩
  known := rfl
  evaluated := rfl
  pointers := rfl
  pointerVars := rfl
  staticsGood := .empty
  statics := by intro name n h; cases h

theorem noFacts_in : EnvIn noFacts [key (var "p")] := noFacts_initial.scope.mono (S := []) (by simp)

theorem noFacts_ok : EnvOK program noFacts ρ H := noFacts_initial.claims (by intro name n h; cases h)

/-- For each closed heap and each value of `p`, the simplified code has the
behavior of the source. -/
example (ρ : Rho) (H : Heap) (closed : Closed program ρ H) :
    ∃ e' fv, simplifyExpr noFacts callTwice = some (.«(,)» e' fv) ∧ Refines program ρ callTwice H program ρ e' H :=
  simplifyExpr_refines program_keeps program_respects noFacts_initial.tables (S := [key (var "p")]) (by decide +kernel)
    (by decide +kernel) (by decide +kernel) noFacts_in noFacts_ok closed

/-! ## A case and stores

The simplifier removes the second store, selects the alternative, and removes
the fetch. The source has three cells more than its start, and the target has
two. -/

/-- The node of the constructor `Pair`. -/
def pairOf (v w : GrinValue) : GrinNode := ⟨.GrinConstructor "Pair" 0, list [v, w]⟩

/-- `a <- store (Box p); b <- store (Box p); case b of Box x -> store (Pair a x)` -/
def shared : GrinExpr :=
  bind "a" (.GrinStore (box (use "p"))) <| bind "b" (.GrinStore (box (use "p"))) <|
    .GrinCase (use "b") (var "c")
      (list [⟨.GrinDataAlt "Unit" 0, list [], .GrinConstant (list [use "b"])⟩,
       ⟨.GrinDataAlt "Box" 0, list [var "x"], bind "d" (.GrinStore (pairOf (use "a") (use "b"))) (.GrinStore (pairOf (use "d") (use "x")))⟩])

#guard match simplifyExpr noFacts shared with
  | some (.«(,)» e _) =>
    same (runIn (pointing 0) [node] shared)
      (.result [.loc 4] [node, .node (tag "Box") [.loc 0], .node (tag "Box") [.loc 0],
        .node (tag "Pair") [.loc 1, .loc 2], .node (tag "Pair") [.loc 3, .loc 0]]) &&
    same (runIn (pointing 0) [node] e)
      (.result [.loc 3] [node, .node (tag "Box") [.loc 0],
        .node (tag "Pair") [.loc 1, .loc 1], .node (tag "Pair") [.loc 2, .loc 0]])
  | none => false

/-- The theorem includes this code. The two results are not equal, but a
relation between the addresses connects them. -/
example (ρ : Rho) (H : Heap) (closed : Closed program ρ H) :
    ∃ e' fv, simplifyExpr noFacts shared = some (.«(,)» e' fv) ∧ Refines program ρ shared H program ρ e' H :=
  simplifyExpr_refines program_keeps program_respects noFacts_initial.tables (S := [key (var "p")]) (by decide +kernel)
    (by decide +kernel) (by decide +kernel) noFacts_in noFacts_ok closed

/-! ## Without the conditions

Each example breaks one precondition of the theorems. The source and the
target then have different results. -/

-- The fact about `p` is false: it points at an indirection. The evaluation
-- gives cell 1, but the constant gives cell 0.
#guard same (runIn (pointing 0) [.ind 1, node] (eval (use "p"))) (.result [.loc 1] [.ind 1, node])
#guard same (runIn (pointing 0) [.ind 1, node] (.GrinConstant (list [use "p"]))) (.result [.loc 0] [.ind 1, node])

/-- `q <- store (Box x); x <- constant 2; fetch Box q`. The second bind uses
the name `x` again. The simplifier replaces the fetch with `x`, which is now
the other `x`. GRIN needs a new name for each binder. The program
`tests/driver/programs/reused-binder.yaml` shows the same result in Haskell. -/
def shadowed : GrinExpr :=
  .GrinBind (list [var "q"]) (.GrinStore (box (use "x")))
    (.GrinBind (list [var "x"]) (.GrinConstant (list [int 2])) (.GrinFetch (.GrinConstructor "Box" 0) (use "q")))

def withX : Rho := Rho.empty.set (var "x") one

#guard same (runIn withX [] shadowed) (.result [one] [node])
#guard match simplifyExpr noFacts shadowed with
  | some (.«(,)» e _) => same (runIn withX [] e) (.result [.lit (.GrinLitInt .IntRep (.IS 2))] [])
  | none => false

-- The test finds the second use of the name.
#guard !inFragment noFacts [key (var "x")] shadowed

/-- A program with an operation that compares two pointers. This operation
does not have the property `PrimsRespect`. GRIN has such an operation,
`reallyUnsafePtrEquality#`. Its result has no guarantee in Haskell. -/
def comparing : Program :=
  { program with prim := fun _ ws H =>
      match ws with
      | [.loc a, .loc b] => some ([.lit (.GrinLitInt .IntRep (.IS (if a = b then 1 else 0)))], H)
      | _ => none }

/-- `a <- store (Box 1); b <- store (Box 1); same a b` -/
def compared : GrinExpr :=
  bind "a" (.GrinStore (box (use "x"))) <| bind "b" (.GrinStore (box (use "x"))) <|
    .GrinPrimitiveCall .IntRep "same" (list [use "a", use "b"])

-- The source has two cells, and the target has one. The results differ.
#guard same (run comparing 100 ⟨.run withX compared, [], []⟩) (.result [.lit (.GrinLitInt .IntRep (.IS 0))] [node, node])
#guard match simplifyExpr noFacts compared with
  | some (.«(,)» e _) => same (run comparing 100 ⟨.run withX e, [], []⟩) (.result [.lit (.GrinLitInt .IntRep (.IS 1))] [node])
  | none => false

/-- A default alternative before a data alternative. The interpreter takes the
first alternative that matches, and the simplifier takes the data alternative.
The compiler puts the default alternative at the end. -/
def defaultFirst : GrinExpr :=
  bind "q" (.GrinStore (box (int 1))) <|
    .GrinCase (use "q") (var "c") (list [⟨.GrinDefaultAlt, list [], .GrinConstant (list [int 2])⟩, ⟨.GrinDataAlt "Box" 0, list [⟨"x", 0, .IntRep⟩], .GrinConstant (list [int 3])⟩])

#guard same (runIn Rho.empty [] defaultFirst) (.result [.lit (.GrinLitInt .IntRep (.IS 2))] [node])
#guard gives noFacts defaultFirst (.GrinConstant (list [int 3]))
#guard !inFragment noFacts [] defaultFirst

end Examples
