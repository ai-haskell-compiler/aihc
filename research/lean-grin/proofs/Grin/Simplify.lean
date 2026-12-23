import Grin.Equality
import Grin.WholeProgram

/-!
# The generated simplifier is correct on straight-line code

* `simplifyExpr_eval`: the rule for `eval`, as an equation of the generated
  function.
* `eval_rule_correct`: the rule keeps the result and the heap.
* `simplifyExpr_correct`: for straight-line code, the generated `simplifyExpr`
  gives a result, and the result refines the source.
* `simplifyProgram_correct`: the same for all function bodies of a program at
  the same time.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

variable {P : Program}

/-! ## The rule -/

/-- The rule for `eval` in the generated code. -/
theorem simplifyExpr_eval (known : isEvaluated env v = true) (lifted : isLiftedRuntimeRep rep = true) :
    simplifyExpr env (.GrinEval mode rep v) = some (.GrinConstant [v], freeValueVars v) := by
  rw [simplifyExpr.eq_def]
  simp only [known, lifted]
  rfl

/-- The rule for `eval` is correct. The result of the simplifier and the
source go to the same state, with each stack. The heap does not change. -/
theorem eval_rule_correct (ok : EnvOK P env ρ H) (known : isEvaluated env v = true)
    (lifted : isLiftedRuntimeRep rep = true) :
    ∃ e' fv w, simplifyExpr env (.GrinEval mode rep v) = some (e', fv) ∧
      Steps P ⟨.run ρ (.GrinEval mode rep v), K, H⟩ ⟨.ret [w], K, H⟩ ∧
      Steps P ⟨.run ρ e', K, H⟩ ⟨.ret [w], K, H⟩ :=
  let ⟨w, found, whnf⟩ := isEvaluated_whnf ok known
  ⟨_, _, w, simplifyExpr_eval known lifted, eval_whnf found whnf, .one (constant_step found)⟩

/-! ## Straight-line code -/

/-- The simplifier does not inline this function, and it has no worker for
its result. -/
def Direct (env : Env) (f : FunctionName) : Prop :=
  env.envUnfoldings.lookup f = none ∧ env.envBoxWorkers.lookup f = none

/-- Straight-line code: binds of constants, evaluations, fetches, calls, and
primitive operations. All variables are in scope, and each binder is new.
`D` has the functions that a call can name. -/
inductive Straight (D : FunctionName → Prop) : Scope → GrinExpr → Prop where
  | constant : (∀ v ∈ vs, ValueIn S v) → Straight D S (.GrinConstant vs)
  | eval : ValueIn S v → Straight D S (.GrinEval .EvalUpdate rep v)
  | fetch : ValueIn S v → Straight D S (.GrinFetch tag v)
  | call : D f → (∀ v ∈ vs, ValueIn S v) → Straight D S (.GrinCall rep f vs)
  | prim : (∀ v ∈ vs, ValueIn S v) → Straight D S (.GrinPrimitiveCall rep name vs)
  | bind : Straight D S e → Fresh S xs → Straight D (S.add xs) body →
      Straight D S (.GrinBind xs e body)

/-- The form of an expression that the simplifier gives for straight-line
code. -/
inductive Flat (D : FunctionName → Prop) : GrinExpr → Prop where
  | constant : Flat D (.GrinConstant vs)
  | eval : Flat D (.GrinEval .EvalUpdate rep v)
  | fetch : Flat D (.GrinFetch tag v)
  | call : D f → Flat D (.GrinCall rep f vs)
  | prim : Flat D (.GrinPrimitiveCall rep name vs)
  | bind : Flat D body → Flat D (.GrinBind xs e body)

variable {D : FunctionName → Prop}

theorem Flat.notCaseValue (h : Flat D e) : unboxedCase_isCaseValue e = false := by
  induction h <;> simp_all [unboxedCase_isCaseValue]

theorem unboxedCase_none (h : unboxedCase_isCaseValue e = false) :
    unboxedCase env xs e body = some none := by
  unfold unboxedCase
  split
  · simp [h]
  · rfl

theorem Flat.unboxedCall_none (h : Flat D e) (direct : ∀ f, D f → Direct env f) :
    unboxedCall env xs e body = none := by
  unfold unboxedCall
  split
  · cases h with
    | call member =>
      split
      · simp only [(direct _ member).2]
      · rfl
  · rfl

/-- What the simplifier gives for a source with the scope `S`. -/
structure Good (P : Program) (D : FunctionName → Prop) (S : Scope) (e' : GrinExpr)
    (fv : Hs.Set GrinVar) : Prop where
  flat : Flat D e'
  covers : Covers P e' fv
  /-- The free variables are in scope. -/
  inside : ∀ x, fv.Has x → key x ∈ S
  /-- The free variables include the operands. -/
  operands : ∀ S', (∀ x, fv.Has x → key x ∈ S') → OperandsIn S' e'

theorem has_freeValueVars : (freeValueVars v).Has x ↔ ∃ y, v = .GrinVarValue y ∧ key y = key x := by
  cases v <;> simp [freeValueVars, compare_eq]

theorem ValueIn.inside (h : ValueIn S v) (has : (freeValueVars v).Has x) : key x ∈ S := by
  obtain ⟨y, rfl, same⟩ := has_freeValueVars.mp has
  exact same ▸ h

theorem ValueIn.of_inside (h : ∀ x, (freeValueVars v).Has x → key x ∈ S) : ValueIn S v := by
  cases v with
  | GrinVarValue x => exact h x (has_freeValueVars.mpr ⟨x, rfl, rfl⟩)
  | _ => trivial

theorem values_inside (h : ∀ v ∈ vs, ValueIn S v) (has : (Hs.foldMap freeValueVars vs).Has x) :
    key x ∈ S := by
  obtain ⟨v, member, has⟩ := Hs.Set.has_foldMap.mp has
  exact (h v member).inside has

theorem good_constant (h : ∀ v ∈ vs, ValueIn S v) :
    Good P D S (.GrinConstant vs) (Hs.foldMap freeValueVars vs) where
  flat := .constant
  covers := covers_constant
  inside _ has := values_inside h has
  operands _ inside v member :=
    .of_inside fun x has => inside x (Hs.Set.has_foldMap.mpr ⟨v, member, has⟩)

theorem covers_constant_one : Covers P (.GrinConstant [v]) (freeValueVars v) := by
  refine covers_of_step fun _ _ _ _ agree step => ?_
  cases step with
  | constant found =>
    refine .constant (values_agree agree (fun x has => ?_) ▸ found)
    simpa using has

theorem good_constant_one (h : ValueIn S v) : Good P D S (.GrinConstant [v]) (freeValueVars v) where
  flat := .constant
  covers := covers_constant_one
  inside _ has := h.inside has
  operands _ inside w member := by
    obtain rfl := List.mem_singleton.mp member
    exact .of_inside inside

/-- `bindSimplified` keeps the behavior of the bind. -/
theorem bindSimplified_correct (value : Good P D S e fv) (rest : Good P D (S.add xs) body fv')
    (fresh : Fresh S xs) :
    ∃ e' fv'', bindSimplified xs (e, fv) (body, fv') = (e', fv'') ∧ Good P D S e' fv'' ∧
      ∀ ρ H, Refines P ρ H (.GrinBind xs e body) e' := by
  have shrink : ∀ x, fv'.Has x → (∀ y ∈ xs, key y ≠ key x) → key x ∈ S := by
    intro x has other
    rcases List.mem_append.mp (rest.inside x has) with bound | member
    · obtain ⟨y, member, same⟩ := List.mem_map.mp bound
      exact absurd same (other y member)
    · exact member
  simp only [bindSimplified]
  split
  · -- The body does not use the constant.
    next unused =>
    simp only [Bool.and_eq_true, Bool.not_eq_eq_eq_not, Bool.not_true, Hs.any, List.any_eq_false] at unused
    obtain ⟨pure, unused⟩ := unused
    have unused : ∀ x ∈ xs, ¬fv'.Has x := unused
    have shrink : ∀ x, fv'.Has x → key x ∈ S := fun x has => shrink x has fun y member same =>
      unused y member ((Hs.Set.has_congr (compare_eq.mpr same)).mpr has)
    refine ⟨_, _, rfl, ⟨rest.flat, rest.covers, shrink, rest.operands⟩, fun ρ H => ?_⟩
    have flat := value.flat
    cases flat with
    | constant => exact refines_drop rest.covers unused
    | _ => simp [isPureExpression] at pure
  · split
    · -- The body only gives the binders.
      next same =>
      obtain ⟨us, rfl, equal⟩ := constant_beq (P := P) same
      exact ⟨_, _, rfl, value, fun ρ H => refines_tail fresh.1 equal⟩
    · refine ⟨_, _, rfl, ⟨.bind rest.flat, covers_bind value.covers rest.covers, ?_, fun _ _ => trivial⟩,
        fun ρ H => .refl _⟩
      intro x has
      rcases Hs.Set.has_append.mp has with has | has
      · exact value.inside x has
      · simp only [Hs.Set.has_difference, Hs.Set.has_fromList, compare_eq, not_exists, not_and] at has
        exact shrink x has.1 has.2

/-! ## The theorem -/

/-- An evaluation that ends has one number of steps. -/
theorem StepsN.count (h : StepsN P n s t) (h' : StepsN P m s u) (final : Final t) (final' : Final u) :
    n = m := by
  induction h generalizing m with
  | refl =>
    cases h' with
    | refl => rfl
    | step first _ => exact absurd first final.no_step
  | step first _ ih =>
    cases h' with
    | refl => exact absurd first final'.no_step
    | step first' rest =>
      cases first.deterministic first'
      rw [ih rest final]

/-- Two expressions with the same result in a known number of steps. -/
theorem refines_of_runs (source : RunsN P n ρ e H ws H') (target : RunsN P m ρ e' H ws H') (less : m ≤ n) :
    Refines P ρ H e e' where
  safe _ := safe_of_final (runs_iff.mpr ⟨m, target⟩) ⟨_, _, rfl⟩
  forward _ run := by
    obtain ⟨rfl, rfl⟩ := (runs_iff.mpr ⟨_, run⟩).deterministic (runs_iff.mpr ⟨n, source⟩)
    cases run.count source ⟨_, _, rfl⟩ ⟨_, _, rfl⟩
    exact ⟨m, less, target⟩
  backward _ run := by
    obtain ⟨rfl, rfl⟩ := run.deterministic (runs_iff.mpr ⟨m, target⟩)
    exact runs_iff.mpr ⟨n, source⟩

theorem Refines.of_safe (h : Safe P ρ e H → Refines P ρ H e e') : Refines P ρ H e e' :=
  ⟨fun safe => (h safe).safe safe, fun safe => (h safe).forward safe, fun safe => (h safe).backward safe⟩

/-- A fetch from a known node gives the fields of the node. -/
theorem refines_fetch (ok : EnvOK P env ρ H) (known : knownNode env v = some ⟨tag, fields⟩) :
    Refines P ρ H (.GrinFetch tag v) (.GrinConstant fields) := by
  refine .of_safe fun safe => ?_
  obtain ⟨t, first⟩ := safe.first
  obtain ⟨a, ws, pointer, found, c, cell, stored⟩ := knownNode_points ok known
  cases first with
  | fetch pointer' cell' =>
    rw [pointer] at pointer'
    cases pointer'
    rw [cell] at cell'
    cases cell'
    have same : ∀ {ws'}, (storedCell tag ws).Later (storedCell tag ws') → ws' = ws := by
      cases tag <;> simp [storedCell, Cell.Later]
    cases same stored
    exact refines_of_runs (.step (.fetch pointer cell) .refl) (.step (.constant found) .refl) (Nat.le_refl _)

theorem bindResults_direct (direct : ∀ f, D f → Direct env f) :
    ∀ f, D f → Direct (bindResults env xs e) f := by
  have forgotten : ∀ {xs}, ∀ f, D f → Direct (forget xs env) f := fun f member => direct f member
  have knows : ∀ {x n env}, (∀ f, D f → Direct env f) → ∀ f, D f → Direct (know x n env) f := by
    intro x n env direct f member
    have unfoldings : (know x n env).envUnfoldings = env.envUnfoldings := by
      simp only [know]; repeat' split
      all_goals rfl
    have workers : (know x n env).envBoxWorkers = env.envBoxWorkers := by
      simp only [know]; repeat' split
      all_goals rfl
    exact ⟨unfoldings ▸ (direct f member).1, workers ▸ (direct f member).2⟩
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added
  cases added with
  | nothing => exact forgotten
  | store => exact knows forgotten
  | copyKnown => exact knows forgotten
  | copyEvaluated => exact fun f member => direct f member
  | eval => exact fun f member => direct f member
  | fetch => exact knows forgotten

/-- The generated `simplifyExpr` gives a result for straight-line code, and
the result refines the source. -/
theorem simplifyExpr_correct (prims : P.PrimsKeepNodes) (straight : Straight D S e) :
    ∀ env, (∀ f, D f → Direct env f) → EnvIn env S →
      ∃ e' fv, simplifyExpr env e = some (e', fv) ∧ Good P D S e' fv ∧
        ∀ ρ H, EnvOK P env ρ H → Refines P ρ H e e' := by
  induction straight with
  | constant inside =>
    intro env _ _
    refine ⟨_, _, by rw [simplifyExpr.eq_def]; rfl, ?_, fun _ _ _ => .refl _⟩
    rw [freeExprVars]
    exact good_constant inside
  | @eval S v rep inside =>
    intro env _ _
    by_cases applies : isEvaluated env v = true ∧ isLiftedRuntimeRep rep = true
    · refine ⟨_, _, simplifyExpr_eval applies.1 applies.2, good_constant_one inside, fun ρ H ok => ?_⟩
      obtain ⟨w, found, whnf⟩ := isEvaluated_whnf ok applies.1
      obtain ⟨n, source⟩ := steps_iff.mp (eval_whnf (mode := .EvalUpdate) (rep := rep) (K := []) found whnf)
      refine refines_of_runs source (.step (constant_step found) .refl) ?_
      cases source with
      | step => omega
    · refine ⟨.GrinEval .EvalUpdate rep v, freeExprVars (.GrinEval .EvalUpdate rep v), ?_, ?_, fun _ _ _ => .refl _⟩
      · rw [simplifyExpr.eq_def]
        simp only []
        repeat' split
        all_goals first
          | rfl
          | simp_all
      · rw [freeExprVars]
        exact ⟨.eval, covers_eval, fun _ has => inside.inside has, fun _ _ => trivial⟩
  | @fetch S v tag inside =>
    intro env _ scope
    have same : Good P D S (.GrinFetch tag v) (freeExprVars (.GrinFetch tag v)) := by
      rw [freeExprVars]
      exact ⟨.fetch, covers_fetch, fun _ has => inside.inside has, fun _ h => .of_inside h⟩
    rw [simplifyExpr.eq_def]
    simp only []
    split
    · next tag' fields known =>
      split
      · next equal =>
        obtain rfl := eq_of_beq equal
        refine ⟨_, _, rfl, good_constant (knownNode_in scope known),
          fun ρ H ok => refines_fetch ok known⟩
      · exact ⟨_, _, rfl, same, fun _ _ _ => .refl _⟩
    · exact ⟨_, _, rfl, same, fun _ _ _ => .refl _⟩
  | @call f vs S rep member inside =>
    intro env direct _
    refine ⟨.GrinCall rep f vs, freeExprVars (.GrinCall rep f vs), ?_, ?_, fun _ _ _ => .refl _⟩
    · have kept : inlineCall env Hs.Set.empty rep f vs = some none := by
        rw [inlineCall.eq_def, (direct f member).1]
        rfl
      rw [simplifyExpr.eq_def]
      simp only [kept]
      rfl
    · rw [freeExprVars]
      exact ⟨.call member, covers_call, fun _ has => values_inside inside has, fun _ _ => trivial⟩
  | @prim vs S rep name inside =>
    intro env _ _
    refine ⟨.GrinPrimitiveCall rep name vs, freeExprVars (.GrinPrimitiveCall rep name vs), by rw [simplifyExpr.eq_def]; rfl, ?_, fun _ _ _ => .refl _⟩
    rw [freeExprVars]
    exact ⟨.prim, covers_prim, fun _ has => values_inside inside has, fun _ _ => trivial⟩
  | @bind S e xs body first fresh second ihFirst ihSecond =>
    intro env direct scope
    obtain ⟨e₁, fv₁, simplified₁, good₁, correct₁⟩ := ihFirst env direct scope
    have operands : OperandsIn S e₁ := good₁.operands S good₁.inside
    obtain ⟨body₁, fv₂, simplified₂, good₂, correct₂⟩ :=
      ihSecond (bindResults env xs e₁) (bindResults_direct direct) (bindResults_in scope operands)
    obtain ⟨e', fv, result, good, correct⟩ := bindSimplified_correct good₁ good₂ fresh
    refine ⟨e', fv, ?_, good, fun ρ H ok => .trans (.bind (correct₁ ρ H ok) ?_) (correct ρ H)⟩
    · rw [simplifyExpr.eq_def]
      cases first <;>
        simp [isMatchFailure, simplified₁, simplified₂, good₁.flat.unboxedCall_none direct,
          unboxedCase_none good₁.flat.notCaseValue, result]
    · intro ws H₁ run length
      have run₁ := ((correct₁ ρ H ok).results (safe_of_final run ⟨_, _, rfl⟩)).mp run
      exact correct₂ _ _ (bindResults_ok prims ok scope fresh operands run₁ length)

/-! ## Whole programs -/

/-- The environment at the start of a function body. It has claims about
globals only. -/
structure Initial (env : Env) : Prop where
  known : ∀ x, env.envKnown.lookup x = none
  evaluated : ∀ x, ¬env.envEvaluated.Has x
  statics : ∀ name n, env.envStatics.lookup name = some n → ∀ v ∈ n.grinNodeFields, ValueIn [] v

/-- Each global that the environment knows points at its node. -/
def StaticsOK (P : Program) (env : Env) (H : Heap) : Prop :=
  ∀ name n, env.envStatics.lookup name = some n → Points P H Rho.empty (.GrinGlobalValue name) n

/-- The generated simplifier on a function body, when the body is
straight-line code. Other bodies stay. -/
noncomputable def simplifyBody (D : FunctionName → Prop) (env : Env) (parameters : List GrinVar)
    (body : GrinExpr) : GrinExpr :=
  open Classical in
  if Straight D (Scope.add [] parameters) body then
    match simplifyExpr env body with
    | some (body', _) => body'
    | none => body
  else body

/-- The simplification of all straight-line functions at the same time keeps
the behavior of each expression. -/
theorem simplifyProgram_correct (prims : P.PrimsKeepNodes) (direct : ∀ f, D f → Direct env f)
    (start : Initial env) (statics : StaticsOK P env H) (safe : Safe P ρ e H) :
    Safe (P.mapBodies (simplifyBody D env)) ρ e H ∧
      ∀ ws H', Runs P ρ e H ws H' ↔ Runs (P.mapBodies (simplifyBody D env)) ρ e H ws H' := by
  refine Replaces.correct (Good := StaticsOK P env) ⟨prims, ?_, ?_⟩ statics safe
  · exact fun statics later name n known => (statics name n known).later later
  · intro f parameters body _ ws H _ statics
    unfold simplifyBody
    split
    · next straight =>
      obtain ⟨body', fv, result, _, correct⟩ :=
        simplifyExpr_correct prims straight env direct ⟨by simp [start.known], fun name n known v member =>
          (start.statics name n known v member).mono (by simp)⟩
      rw [result]
      exact correct _ _ ⟨by simp [start.known], fun x has => absurd has (start.evaluated x), statics⟩
    · exact .refl _

end Grin
