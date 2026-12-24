import Grin.Refinement
import Grin.Simplify

/-!
# Whole programs

`simplifyProgram_correct`: the simplification of all functions in the class at
the same time refines the program.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Simplify

variable {P P' : Program} {Inv : Heap → Prop} {E : Env}

/-- The program with a new body for each function. -/
def Program.mapBodies (P : Program) (new : List GrinVar → GrinExpr → GrinExpr) : Program :=
  { P with functions := fun f => (P.functions f).map fun (parameters, body) => (parameters, new parameters body) }

/-- The theorem includes the body of a function. -/
def bodyInFragment (E : Env) (parameters : List GrinVar) (body : GrinExpr) : Bool :=
  inFragment E (Scope.add [] parameters) body

/-- The generated simplifier on a function body, when the class has the body.
Other bodies stay. -/
def simplifyBody (E : Env) (parameters : List GrinVar) (body : GrinExpr) : GrinExpr :=
  if bodyInFragment E parameters body then
    match simplifyExpr E body with
    | some (body', _) => body'
    | none => body
  else body

/-- The environment at the start of a function body. It has claims about
globals only. -/
structure Initial (E : Env) : Prop where
  known : ∀ x, E.envKnown.lookup x = none
  evaluated : ∀ x, ¬E.envEvaluated.Has x
  pointers : ∀ k, E.envPointers.lookup k = none
  statics : ∀ name n, E.envStatics.lookup name = some n → ∀ v ∈ n.grinNodeFields, ValueIn [] v

theorem Initial.scope (start : Initial E) : EnvIn E S where
  known := by simp [start.known]
  evaluated x has := absurd has (start.evaluated x)
  pointers := by simp [start.pointers]
  statics := start.statics

theorem Initial.claims (start : Initial E) (statics : StaticsOK P E.envStatics H) : EnvOK P E ρ H where
  known := by simp [start.known]
  evaluated x has := absurd has (start.evaluated x)
  pointers := by simp [start.pointers]
  statics := statics

/-- New bodies are correct when each pair of bodies has related evaluations.
The proof is an induction on the limit. -/
theorem level_related (set : Setting P P' Inv)
    (bodies : ∀ {f parameters body body'}, P.functions f = some (parameters, body) →
      P'.functions f = some (parameters, body') →
      ∀ {L L' R ws ws' H H'}, LevelRel P P' Inv L L' → LevelOK L → Conf P Inv R H H' → VRels R ws ws' →
        Related P Inv R (exec P L (Rho.empty.bind parameters ws) body H)
          (exec P' L' (Rho.empty.bind parameters ws') body' H')) :
    ∀ n, LevelRel P P' Inv (level P n) (level P' n)
  | 0 => ⟨fun _ _ _ _ _ => trivial, fun _ _ => trivial⟩
  | n + 1 =>
    ⟨fun found found' _ conf results =>
        bodies found found' (level_related set bodies n) (level_ok set.keeps n) conf results,
      fun conf r => forceWith_related set (level_related set bodies n) conf r⟩

/-- The simplification of an expression, in a program that stays. -/
theorem simplifyExpr_refines (keeps : P.PrimsKeepNodes) (respects : P.PrimsRespect)
    (inside : inFragment E S e = true) (scope : EnvIn E S) (claims : EnvOK P E ρ H) (closed : Closed P ρ H) :
    ∃ e' fv, simplifyExpr E e = some (e', fv) ∧ Refines P ρ e H P ρ e' H := by
  have set : Setting P P (StaticsOK P E.envStatics) := ⟨keeps, respects, rfl, rfl, fun _ => rfl, .later⟩
  have empty : ∀ {R K}, ERel R K Rho.empty Rho.empty := fun _ _ _ h => by simp [Rho.empty] at h
  have levels := level_related set (by
    intro f parameters body body' found found' L L' R ws ws' H H' levels ok conf results
    cases found.symm.trans found'
    exact exec_equal set levels ok body conf (empty.bind_all results))
  obtain ⟨e', fv, result, _, correct⟩ := simplifyExpr_correct set inside ⟨rfl, rfl, rfl⟩ scope
  exact ⟨e', fv, result, refines_of_related fun n =>
    correct.related (levels n) (level_ok keeps n) claims (closed.conf claims.statics) closed.variables_same⟩

/-- The simplification of all functions in the class at the same time refines
each expression. -/
theorem simplifyProgram_correct (keeps : P.PrimsKeepNodes) (respects : P.PrimsRespect) (start : Initial E)
    (statics : StaticsOK P E.envStatics H) (closed : Closed P ρ H) :
    Refines P ρ e H (P.mapBodies (simplifyBody E)) ρ e H := by
  have set : Setting P (P.mapBodies (simplifyBody E)) (StaticsOK P E.envStatics) :=
    ⟨keeps, respects, rfl, rfl, fun f => by simp [Program.mapBodies, Function.comp_def], .later⟩
  have empty : ∀ {R K}, ERel R K Rho.empty Rho.empty := fun _ _ _ h => by simp [Rho.empty] at h
  have levels := level_related set (by
    intro f parameters body body' found found' L L' R ws ws' H H' levels ok conf results
    simp only [Program.mapBodies, found, Option.map_some, Option.some.injEq, Prod.mk.injEq, true_and] at found'
    subst found'
    have equal := exec_equal set levels ok body conf (empty.bind_all (xs := parameters) results)
    unfold simplifyBody
    split
    · next inside =>
      obtain ⟨body', fv, result, _, correct⟩ := simplifyExpr_correct set inside ⟨rfl, rfl, rfl⟩ start.scope
      rw [result]
      exact correct.related levels ok (start.claims conf.inv) conf
        ((empty.bind_all results).sub (fun _ _ => trivial) (.refl _))
    · exact equal)
  exact refines_of_related fun n =>
    exec_equal set (levels n) (level_ok keeps n) e (closed.conf statics) closed.variables_same

end Grin
