import Fc.Aihc.Grin.Simplify

/-!
# The first theorems about the translation of the whole program

The other proofs use the code of the first translator. These theorems use the
code that `aihc-fc-lean` made from System FC. They show that Lean can unfold the
recursive functions of the simplifier.

The translator makes a copy of a library function when an argument contains a
recursive call. `simplifyExpr_map` shows that such a copy is equal to the library
function. Thus a theorem about `map` also applies to the copy.
-/

namespace Fc
open Aihc.Grin.Simplify Aihc.Grin.Syntax Aihc.Grin.Analysis

/-- The simplifier does not change a constant. -/
theorem simplifyExpr_constant (env : Env) (values : GHC.Types.«[]» GrinValue) :
    simplifyExpr env (.GrinConstant values) =
      (freeExprVars (.GrinConstant values)).bind fun free => some (.«(,)» (.GrinConstant values) free) := by
  rw [simplifyExpr.eq_def]
  show ((freeExprVars (.GrinConstant values)).bind _).bind _ = _
  cases freeExprVars (.GrinConstant values) <;> rfl

/-- A bind does not return when one of its two parts does not return. -/
theorem doesNotReturn_bind (functions : Data.Set.Internal.Set FunctionName) (vars) (value body : GrinExpr) :
    doesNotReturn functions (.GrinBind vars value body) =
      (doesNotReturn functions value).bind fun
        | .True => some .True
        | .False => doesNotReturn functions body := by
  rw [doesNotReturn.eq_def]
  show Option.bind _ _ = _
  congr 1; funext stops; cases stops <;> rfl

/-- The copy of `map` in `simplifyExpr` is equal to `map` with the known
function. -/
theorem simplifyExpr_map (env : Env) (scrutinee : GrinValue) (binder : GrinVar) (alternatives) :
    «simplifyExpr.map» env scrutinee binder alternatives =
      GHC.Internal.Base.map _ _ (simplifyAlternative env scrutinee binder) alternatives := by
  induction alternatives with
  | «[]» => rw [«simplifyExpr.map».eq_def, GHC.Internal.Base.map.eq_def]
  | «:» first rest ih => rw [«simplifyExpr.map».eq_def, GHC.Internal.Base.map.eq_def]; simp only [ih]

end Fc
