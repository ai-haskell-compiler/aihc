import Lean
import Grin.Executable
import Grin.EvalRule
import Grin.FromCore
import Grin.Containers.Facts
import Grin.WholeProgram

/-!
# The axioms of the main theorems

Lean stops here when a theorem uses an axiom that is not in this list. A proof
with `sorry` uses the axiom `sorryAx`, so it also fails.
-/

open Lean Elab Command in
/-- Fail when a theorem uses an axiom other than the three axioms of Lean. -/
elab "#standard_axioms " names:ident+ : command => liftTermElabM do
  for name in names do
    let theoremName ← realizeGlobalConstNoOverloadWithInfo name
    for used in ← collectAxioms theoremName do
      unless used ∈ [``propext, ``Classical.choice, ``Quot.sound] do
        throwErrorAt name "{theoremName} uses the axiom {used}"

#standard_axioms
  Grin.Step.deterministic
  Grin.step?_iff
  Grin.run_result
  Grin.run_error
  Grin.isEvaluated_whnf
  Grin.bindResults_ok
  Grin.eval_rule_correct
  Grin.Refines.diverges
  Grin.runs_iff
  Grin.safe_iff
  Grin.simplifyExpr_correct
  Grin.simplifyExpr_refines
  Grin.simplifyProgram_correct
  Fc.simplifyExpr_constant
  Fc.doesNotReturn_bind
  Fc.simplifyExpr_map
  Fc.Containers.functionName_orders
  Fc.Containers.grinVar_orders
  Fc.setFoldr_eq
  Fc.GoodSet.member
  Fc.GoodSet.insert
  Fc.GoodSet.delete
  Fc.GoodSet.union
  Fc.GoodSet.intersection
  Fc.GoodSet.difference
  Fc.GoodSet.disjoint
  Fc.GoodSet.fromList
  Fc.foldrWithKey_eq
  Fc.toAscList_eq
  Fc.GoodMap.lookup
  Fc.GoodMap.member
  Fc.GoodMap.findWithDefault
  Fc.GoodMap.insert
  Fc.GoodMap.strictInsert
  Fc.GoodMap.delete
  Fc.GoodMap.filterWithKey
  Fc.GoodMap.fromList
  Fc.lookup_insert
