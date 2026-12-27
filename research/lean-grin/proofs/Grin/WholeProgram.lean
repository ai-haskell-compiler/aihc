import Grin.Refinement
import Grin.Simplify

/-!
# Whole programs

`simplifyProgram_correct`: the simplification of all functions in the class at
the same time refines the program.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Simplify

variable {P P' : Program} {Inv : Heap → Prop} {E : Env}

/-- The program with a new body for each function. -/
def Program.mapBodies (P : Program) (new : List GrinVar → GrinExpr → GrinExpr) : Program :=
  { P with functions := fun f => (P.functions f).map fun (parameters, body) => (parameters, new parameters body) }

/-- The theorem includes the body of a function. The size of the body and of
the environment has a limit of `2^58`. -/
def bodyInFragment (E : Env) (parameters : List GrinVar) (body : GrinExpr) : Bool :=
  inFragment E (Scope.add [] parameters) body && parameters.length + weight body < space

/-- The generated simplifier on a function body, when the class has the body.
Other bodies stay. -/
def simplifyBody (E : Env) (parameters : List GrinVar) (body : GrinExpr) : GrinExpr :=
  if bodyInFragment E parameters body then
    match simplifyExpr E body with
    | some (.«(,)» body' _) => body'
    | none => body
  else body

/-- The environment at the start of a function body, as `simplifyProgram` makes
it. It has claims about globals only. -/
structure Initial (E : Env) : Prop where
  tables : Tables E
  known : envKnown E = .Tip
  evaluated : envEvaluated E = .Tip
  pointers : envPointers E = .Tip
  pointerVars : envPointerVars E = .Tip
  staticsGood : GoodMap textOrder (envStatics E)
  statics : ∀ name n, (envStatics E).get textOrder name = some n →
    (∀ v ∈ items (grinNodeFields n), ValueIn [] v) ∧ (items (grinNodeFields n)).length < limit

theorem Initial.scope (start : Initial E) : EnvIn E S where
  knownGood := start.known ▸ .empty
  evaluatedIn := start.evaluated ▸ setIn_empty
  pointersGood := start.pointers ▸ .empty
  pointerVars := start.pointerVars ▸ setIn_empty
  staticsGood := start.staticsGood
  known := by simp [start.known, Map.get_empty]
  pointers := by simp [start.pointers, Map.get_empty]
  statics := start.statics

theorem Initial.claims (start : Initial E) (statics : StaticsOK P (envStatics E) H) : EnvOK P E ρ H where
  known := by simp [start.known, Map.get_empty]
  evaluated k has := absurd (start.evaluated ▸ has) in_empty
  pointers := by simp [start.pointers, Map.get_empty]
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
    (tables : Tables E)
    (inside : inFragment E S e = true) (size : S.length + weight e < space) (pointers : (envPointers E).count + weight e < space)
    (scope : EnvIn E S) (claims : EnvOK P E ρ H) (closed : Closed P ρ H) :
    ∃ e' fv, simplifyExpr E e = some (.«(,)» e' fv) ∧ Refines P ρ e H P ρ e' H := by
  have set : Setting P P (StaticsOK P (envStatics E)) := ⟨keeps, respects, rfl, rfl, fun _ => rfl, .later⟩
  have empty : ∀ {R K}, ERel R K Rho.empty Rho.empty := fun _ _ _ h => by simp [Rho.empty] at h
  have levels := level_related set (by
    intro f parameters body body' found found' L L' R ws ws' H H' levels ok conf results
    cases found.symm.trans found'
    exact exec_equal set levels ok body conf (empty.bind_all results))
  obtain ⟨e', fv, result, _, correct⟩ := simplifyExpr_correct set tables inside ⟨rfl, rfl, rfl⟩ scope size pointers
  exact ⟨e', fv, result, refines_of_related fun n =>
    correct.related (levels n) (level_ok keeps n) claims (closed.conf claims.statics) closed.variables_same⟩

/-- The simplification of all functions in the class at the same time refines
each expression. -/
theorem simplifyProgram_correct (keeps : P.PrimsKeepNodes) (respects : P.PrimsRespect) (start : Initial E)
    (statics : StaticsOK P (envStatics E) H) (closed : Closed P ρ H) :
    Refines P ρ e H (P.mapBodies (simplifyBody E)) ρ e H := by
  have set : Setting P (P.mapBodies (simplifyBody E)) (StaticsOK P (envStatics E)) :=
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
      simp only [bodyInFragment, Bool.and_eq_true, decide_eq_true_eq] at inside
      obtain ⟨body', fv, result, _, correct⟩ := simplifyExpr_correct set start.tables inside.1 ⟨rfl, rfl, rfl⟩ start.scope
        (by simpa [Scope.length_add] using inside.2)
        (by rw [start.pointers]; show 0 + _ < _; omega)
      rw [result]
      exact correct.related levels ok (start.claims conf.inv) conf
        ((empty.bind_all results).sub (fun _ _ => trivial) (.refl _))
    · exact equal)
  exact refines_of_related fun n =>
    exec_equal set (levels n) (level_ok keeps n) e (closed.conf statics) closed.variables_same

end Grin
