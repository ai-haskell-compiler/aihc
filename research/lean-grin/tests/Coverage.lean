import Whole.Fixtures
import Grin.WholeProgram

/-!
# How much code the theorem includes

`bodyInFragment` is the test in `simplifyProgram_correct`. This file counts the
functions of the fixtures that pass it. For the other functions, it counts the
forms that the theorem does not include. The build prints the report.
-/

namespace Coverage

open Grin Whole Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Simplify

mutual
/-- The forms of an expression that `inFragment` does not include. -/
def outside (E : Env) (e : GrinExpr) : List String :=
  match e with
  | .GrinConstant _ | .GrinStore _ | .GrinFetch _ _ | .GrinPrimitiveCall _ _ _ | .GrinEval .EvalUpdate _ _ => []
  | .GrinBind xs e body =>
    (if hasCase e && unboxes E xs body then ["a field of a box from a case"] else []) ++ outside E e ++ outside E body
  | .GrinCase v _ alternatives =>
    (if (items alternatives).all fun alternative => comparable v (grinAltCon alternative) then []
      else ["a literal without a comparison"]) ++ outsideAlts E alternatives
  | .GrinCall _ f _ =>
    if direct E f then []
    else [if ((envUnfoldings E).get textOrder f).isNone then "a call with a box worker" else "an inlined call"]
  | .GrinEval .EvalSingleEntry _ _ => ["a single-entry evaluation"]
  | .GrinApply _ _ _ => ["apply"]
  | .GrinStoreRec _ _ => ["a recursive store"]
  | .GrinThrow _ => ["throw"]
  | _ => ["another form"]
termination_by structural e

def outsideAlts (E : Env) (alternatives : HsList GrinAlt) : List String :=
  match alternatives with
  | .«[]» => []
  | .«:» alternative rest => outsideAlt E alternative ++ outsideAlts E rest
termination_by structural alternatives

def outsideAlt (E : Env) (alternative : GrinAlt) : List String :=
  match alternative with
  | .GrinAlt _ _ rhs => outside E rhs
termination_by structural alternative
end

/-- Count the equal elements of a list. -/
def counts (list : List String) : List (String × Nat) :=
  list.eraseDups.map fun item => (item, list.count item)

def report : String :=
  let bodies := Whole.Fixtures.all.flatMap fun (E, functions) => functions.map fun f => (E, f)
  let included := fun (E, f) => bodyInFragment E (items (grinFunctionParameters f)) (grinFunctionBody f)
  let changed := fun (E, (f : GrinFunction)) =>
    match simplifyExpr E (grinFunctionBody f) with
    | some (.«(,)» body _) => toString (repr body) != toString (repr (grinFunctionBody f))
    | none => false
  let excluded := bodies.filter (!included ·)
  let reasons := excluded.flatMap fun (E, f) =>
    match (outside E (grinFunctionBody f)).eraseDups with
    | [] => ["a binder that is not new"]
    | forms => forms
  s!"The theorem includes {(bodies.filter included).length} of {bodies.length} function bodies.\n" ++
  s!"The simplifier changes {(bodies.filter changed).length} bodies. " ++
  s!"The theorem includes {(bodies.filter fun b => changed b && included b).length} of them.\n" ++
  s!"Forms in the {excluded.length} other bodies:" ++
  String.join ((counts reasons).map fun (form, count) => s!"\n  {count}  {form}")

#eval IO.println report

end Coverage
