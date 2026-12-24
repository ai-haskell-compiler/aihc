import Aihc.Grin.Simplify

/-!
# The comparison of the Haskell and the Lean simplifier

`Fixtures.lean` and `Random.lean` have inputs, and the results of the Haskell
functions. Each `#guard` runs the generated Lean function on the input. The
comparison uses the printed form of a result, because the generated `==`
ignores the runtime representation of a variable.

These are tests and not proofs. They look for defects of the translator and
of the library functions in `runtime/Hs.lean`.
-/

namespace Compare

open Aihc.Grin.Syntax Aihc.Grin.Simplify

deriving instance Repr for Unfolding, BoxWorker, Env

/-! The driver uses these names for the containers. -/

abbrev list {α : Type} (items : List α) : List α := items
abbrev pair {α β : Type} (left : α) (right : β) : α × β := (left, right)
abbrev just {α : Type} (value : α) : Option α := some value
abbrev nothing {α : Type} : Option α := none
abbrev entries {κ α : Type} [Ord κ] (items : List (κ × α)) := Hs.Map.fromList items
abbrev elements {α : Type} [Ord α] (items : List α) := Hs.Set.fromList items
abbrev functionName (name : String) : FunctionName := ⟨name⟩
abbrev character (code : Nat) : Char := Char.ofNat code
abbrev bytes (items : List UInt8) : List UInt8 := items

def same {α : Type} [Repr α] (left right : α) : Bool :=
  toString (repr left) == toString (repr right)

/-- The result and its free variables are those of Haskell. -/
def sameResult (env : Env) (expression : GrinExpr) (expected : GrinExpr × List GrinVar) : Bool :=
  match simplifyExpr env expression with
  | some (result, free) =>
    same result expected.1 && (Hs.Set.toList free).map (fun x => (x.grinVarName, x.grinVarUnique))
      == expected.2.map (fun x => (x.grinVarName, x.grinVarUnique))
  | none => false

def sameUnfoldings (functions : List GrinFunction) (expected : List (Option Unfolding)) : Bool :=
  same (functions.map functionUnfolding) expected

end Compare
