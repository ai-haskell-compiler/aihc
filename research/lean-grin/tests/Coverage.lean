import Compare.Fixtures
import Grin.WholeProgram

/-!
# How much code the theorem includes

`bodyInFragment` is the test in `simplifyProgram_correct`. This file counts the
functions of the fixtures that pass it. For the other functions, it counts the
forms that the theorem does not include. The build prints the report.
-/

namespace Coverage

open Grin Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

/-- The forms of an expression that `inFragment` does not include. -/
def outside (E : Env) (e : GrinExpr) : List String :=
  match e with
  | .GrinConstant _ | .GrinStore _ | .GrinFetch _ _ | .GrinPrimitiveCall _ _ _ | .GrinEval .EvalUpdate _ _ => []
  | .GrinBind xs e body =>
    (if hasCase e && unboxes E xs body then ["a field of a box from a case"] else []) ++ outside E e ++ outside E body
  | .GrinCase _ _ alternatives => alternatives.flatMap fun alternative => outside E alternative.grinAltRhs
  | .GrinCall _ f _ =>
    if direct E f then [] else [if (E.envUnfoldings.lookup f).isNone then "a call with a box worker" else "an inlined call"]
  | .GrinEval .EvalSingleEntry _ _ => ["a single-entry evaluation"]
  | .GrinApply _ _ _ => ["apply"]
  | .GrinStoreRec _ _ => ["a recursive store"]
  | .GrinThrow _ => ["throw"]
  | _ => ["another form"]
termination_by sizeOf e
decreasing_by all_goals hs_decreasing

/-- Count the equal elements of a list. -/
def counts (list : List String) : List (String × Nat) :=
  list.eraseDups.map fun item => (item, list.count item)

def report : String :=
  let bodies := Compare.Fixtures.all.flatMap fun (E, functions) => functions.map fun f => (E, f)
  let included := fun (E, f) => bodyInFragment E f.grinFunctionParameters f.grinFunctionBody
  let changed := fun (E, (f : GrinFunction)) =>
    match simplifyExpr E f.grinFunctionBody with
    | some (body, _) => toString (repr body) != toString (repr f.grinFunctionBody)
    | none => false
  let excluded := bodies.filter (!included ·)
  let reasons := excluded.flatMap fun (E, f) =>
    match (outside E f.grinFunctionBody).eraseDups with
    | [] => ["a binder that is not new"]
    | forms => forms
  s!"The theorem includes {(bodies.filter included).length} of {bodies.length} function bodies.\n" ++
  s!"The simplifier changes {(bodies.filter changed).length} bodies. " ++
  s!"The theorem includes {(bodies.filter fun b => changed b && included b).length} of them.\n" ++
  s!"Forms in the {excluded.length} other bodies:" ++
  String.join ((counts reasons).map fun (form, count) => s!"\n  {count}  {form}")

#eval IO.println report

end Coverage
