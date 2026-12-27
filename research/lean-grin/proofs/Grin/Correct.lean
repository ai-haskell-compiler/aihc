import Grin.SimplifyCase

/-!
# What a correct result is

`Correct` is the claim about one call of the generated `simplifyExpr`. This
file proves it for the expressions without parts.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P P' : Program} {Inv : Heap → Prop} {E : Env}

/-! ## The statement -/

/-- The maps that the simplifier makes before it starts have the correct form.
`Data.Map` gives such maps, see `GoodMap.fromList`. -/
structure Tables (E : Env) : Prop where
  unfoldings : GoodMap textOrder (envUnfoldings E)
  workers : GoodMap textOrder (envBoxWorkers E)
  constructors : GoodMap textOrder (envConstructors E)

/-- The form of the result `e'` with the free variables `fv`, for a source `e`
with the scope `S`. -/
structure Good (E : Env) (S : Scope) (e e' : GrinExpr) (fv : Vars) : Prop where
  /-- The free variables are in scope. -/
  free : SetIn S fv
  /-- The free variables include the operands. -/
  operands : ∀ k, Occurs (operands e') k → In fv k
  fields : ∀ n, e' = .GrinStore n → (items (grinNodeFields n)).length < limit
  /-- For a constant, there are no other free variables. -/
  exact : ∀ vs, e' = .GrinConstant vs → ∀ k, In fv k → Occurs (items vs) k
  call : ∀ rep f vs, e' = .GrinCall rep f vs → direct E f = true
  /-- The simplifier does not add a case. -/
  noCase : ∃ answer, «unboxedCase.isCaseValue» e' = some (boolean answer) ∧ (answer = true → hasCase e = true)

theorem Good.operandsIn (good : Good E S e e' fv) (inside : ∀ k, In fv k → k ∈ S') : OperandsIn S' e' := by
  have all := fun k has => inside k (good.operands k has)
  cases e' <;> try trivial
  case GrinConstant => exact values_in.mpr all
  case GrinStore n => exact ⟨values_in.mpr all, good.fields n rfl⟩
  case GrinFetch => exact values_in.mpr all _ (.head _)

/-- The meaning of the result. All claims of `env` are about the source. -/
structure Keeps (P P' : Program) (Inv : Heap → Prop) (env : Env) (e e' : GrinExpr) (fv : Vars) :
    Prop where
  /-- The two evaluations end in the same way, with related results. -/
  related : ∀ {L L' R ρ ρ' H H'}, LevelRel P P' Inv L L' → LevelOK L → EnvOK P env ρ H → Conf P Inv R H H' →
    ERel R (In fv) ρ ρ' → Related P Inv R (exec P L ρ e H) (exec P' L' ρ' e' H')
  /-- The form of the result is true for the values of the source. -/
  learns : ∀ {L ρ H ws H₁}, LevelOK L → EnvOK P env ρ H → exec P L ρ e H = .ok ws H₁ → Learns P env ρ H₁ ws e'
  /-- When the result is a store or a constant, the source ends, and it only
  adds cells to the heap. The simplifier can thus remove it. -/
  quiet : ∀ {L ρ H}, LevelOK L → EnvOK P env ρ H → isPureExpression e' = .True →
    exec P L ρ e H = .err ∨ ∃ ws extra, exec P L ρ e H = .ok ws (H ++ extra)

/-- The simplifier gives a correct result. -/
def Correct (P P' : Program) (Inv : Heap → Prop) (E env : Env) (S : Scope) (e : GrinExpr) : Prop :=
  ∃ e' fv, simplifyExpr env e = some (.«(,)» e' fv) ∧ Good E S e e' fv ∧ Keeps P P' Inv env e e' fv

/-! ## Expressions that the simplifier keeps -/

theorem noCase_atom (h : ∀ v x alternatives, e ≠ .GrinCase v x alternatives) (h' : ∀ xs a b, e ≠ .GrinBind xs a b) :
    «unboxedCase.isCaseValue» e = some (boolean false) := by
  rw [«unboxedCase.isCaseValue».eq_def]
  cases e <;> first | rfl | exact absurd rfl (h _ _ _) | exact absurd rfl (h' _ _ _)

theorem Atom.good (h : Atom E S e) (small : Space S) :
    ∃ fv, freeExprVars e = some fv ∧ Good E S e e fv ∧ ∀ k, In fv k ↔ Occurs (Grin.operands e) k := by
  obtain ⟨fv, eq, free, scope⟩ := h.free small
  refine ⟨fv, eq, ⟨free, fun k => (scope k).mpr, ?_, ?_, ?_, false, ?_, by simp⟩, scope⟩
  · rintro n rfl; cases h; assumption
  · rintro vs rfl k; exact (scope k).mp
  · rintro rep f vs rfl; cases h; assumption
  · exact noCase_atom (by rintro v x alternatives rfl; cases h) (by rintro xs a b rfl; cases h)

theorem Atom.keeps (set : Setting P P' Inv) (h : Atom E S e) (scope : ∀ k, Occurs (Grin.operands e) k → In fv k) :
    Keeps P P' Inv env e e fv where
  related levels ok _ conf envs := by
    refine atomic_related set levels ok conf envs ?_ scope
    cases h <;> trivial
  learns := by
    intro L ρ H ws H₁ ok _ result
    cases h <;> simp only [exec] at result <;> try trivial
    case constant =>
      split at result
      · next found => cases result; exact ⟨_, found, .inl rfl⟩
      · simp at result
    case store =>
      split at result
      · next found => cases result; exact ⟨_, _, rfl, found, _, by simp, .refl _⟩
      · simp at result
    case eval =>
      split at result
      · rcases (evalWith_ok ok result).2 with ⟨l, rfl⟩ | ⟨b, tag, vs, rfl, cell⟩
        · exact ⟨_, rfl, trivial⟩
        · exact ⟨_, rfl, _, _, cell⟩
      · simp at result
    case fetch =>
      split at result
      · next a found =>
        split at result
        · next read =>
          cases result
          obtain ⟨c, cell, read⟩ := Option.bind_eq_some_iff.mp read
          exact ⟨a, found, c, cell, fetched_iff.mp read ▸ .refl _⟩
        · simp at result
      · simp at result
  quiet := by
    intro L ρ H _ _ pure
    cases h <;> simp only [isPureExpression, reduceCtorEq] at pure <;> simp only [exec]
    · split
      · next ws _ => exact .inr ⟨ws, [], by simp⟩
      · exact .inl rfl
    · split
      · exact .inr ⟨_, _, rfl⟩
      · exact .inl rfl

/-- The last rule of the generated code: the expression stays. -/
theorem Atom.correct (set : Setting P P' Inv) (h : Atom E S e) (small : Space S)
    (same : simplifyExpr env e = (freeExprVars e).bind fun fv => some (.«(,)» e fv)) : Correct P P' Inv E env S e := by
  obtain ⟨fv, eq, good, scope⟩ := h.good small
  exact ⟨e, fv, same.trans (bind_eq eq rfl), good, h.keeps set fun k => (scope k).mpr⟩

/-! ## Expressions that become a constant -/

theorem evalWith_whnf {L : Level} (whnf : Whnf H w) : evalWith P L .EvalUpdate w H = .ok [w] H := by
  cases w with
  | lit l => rfl
  | loc a =>
    obtain ⟨tag, ws, cell⟩ := whnf
    simp [evalWith, forceWith, cell]

/-- The source gives the values of the constant, or a runtime error. -/
theorem keeps_constant (set : Setting P P' Inv) (scope : ∀ k, In fv k ↔ Occurs (items vs) k)
    (source : ∀ {L : Level} {ρ H}, EnvOK P env ρ H →
      exec P L ρ e H = .err ∨ ∃ ws, exec P L ρ e H = .ok ws H ∧ values P ρ (items vs) = some ws) :
    Keeps P P' Inv env e (.GrinConstant vs) fv where
  related := by
    intro L L' R ρ ρ' H H' _ _ claims conf envs
    rcases source (L := L) claims with bad | ⟨ws, result, found⟩
    · rw [bad]; trivial
    · obtain ⟨ws', found', rel⟩ := values_related set conf envs (fun k has => (scope k).mpr has) found
      simp only [result, exec, found']
      exact ⟨R, .refl _, conf, rel⟩
  learns := by
    intro L ρ H ws H₁ _ claims result
    rcases source (L := L) claims with bad | ⟨ws, result', found⟩
    · simp [bad] at result
    · rw [result'] at result; cases result; exact ⟨_, found, .inl rfl⟩
  quiet := by
    intro L ρ H _ claims _
    rcases source (L := L) claims with bad | ⟨ws, result, _⟩
    · exact .inl bad
    · exact .inr ⟨ws, [], by simpa using result⟩

theorem good_constant (free : SetIn S fv) (scope : ∀ k, In fv k ↔ Occurs (items vs) k) :
    Good E S e (.GrinConstant vs) fv where
  free := free
  operands k := (scope k).mpr
  fields := by simp
  exact := by rintro _ ⟨⟩ k; exact (scope k).mp
  call := by simp
  noCase := ⟨false, noCase_atom (by simp) (by simp), by simp⟩

/-! ## The rules -/

theorem constant_correct (set : Setting P P' Inv) (inside : ∀ v ∈ items vs, ValueIn S v) (small : Space S) :
    Correct P P' Inv E env S (.GrinConstant vs) :=
  (Atom.constant inside).correct set small (by rw [simplifyExpr.eq_def]; exact Option.bind_fun_some _)

theorem prim_correct (set : Setting P P' Inv) (inside : ∀ v ∈ items vs, ValueIn S v) (small : Space S) :
    Correct P P' Inv E env S (.GrinPrimitiveCall rep name vs) :=
  (Atom.prim inside).correct set small (by rw [simplifyExpr.eq_def]; exact Option.bind_fun_some _)

theorem eval_correct (set : Setting P P' Inv) (inside : ValueIn S v) (scope : EnvIn env S) (small : Space S) :
    Correct P P' Inv E env S (.GrinEval .EvalUpdate rep v) := by
  obtain ⟨answer, evaluated, reason⟩ := isEvaluated_eq scope v
  have kept : simplifyExpr env (.GrinEval .EvalUpdate rep v) =
      if answer && sameRep rep liftedGrinRep then some (.«(,)» (.GrinConstant (.«:» v .«[]»)) (freeValueVars v))
      else (freeExprVars (.GrinEval .EvalUpdate rep v)).bind fun fv => some (.«(,)» (.GrinEval .EvalUpdate rep v) fv) := by
    rw [simplifyExpr.eq_def]
    refine bind_eq evaluated ?_
    cases answer
    · exact Option.bind_fun_some _
    · refine bind_eq (repEq_eq _ _) ?_
      cases sameRep rep liftedGrinRep
      · exact Option.bind_fun_some _
      · rfl
  by_cases applies : (answer && sameRep rep liftedGrinRep) = true
  · rw [ite_eq_left applies] at kept
    have free := freeValue inside
    refine ⟨_, _, kept, good_constant free.1 free.2, keeps_constant set free.2 fun claims => .inr ?_⟩
    obtain ⟨w, found, whnf⟩ := (reason (Bool.and_eq_true _ _ ▸ applies).1).whnf claims
    exact ⟨[w], by simp [exec, found, evalWith_whnf whnf], by simp [values, items, found]⟩
  · rw [ite_eq_right applies] at kept
    exact (Atom.eval inside).correct set small kept

theorem fetch_correct (set : Setting P P' Inv) (inside : ValueIn S v) (scope : EnvIn env S) (small : Space S) :
    Correct P P' Inv E env S (.GrinFetch tag v) := by
  have known := knownNode_eq scope v
  have equation := simplifyExpr.eq_def env (.GrinFetch tag v)
  cases node : knownAt env v with
  | none =>
    rw [node] at known
    exact (Atom.fetch inside).correct set small (equation.trans (bind_eq known (Option.bind_fun_some _)))
  | some n =>
    obtain ⟨tag', fields⟩ := n
    rw [node] at known
    rcases (tagEq_decides tag' tag).cases with ⟨equal, same⟩ | ⟨equal, _⟩
    · obtain ⟨fv, free, inScope, has⟩ := freeValues (knownNode_in scope node).1 small
      refine ⟨_, _, equation.trans (bind_eq known (bind_eq equal (bind_eq free rfl))), good_constant inScope has,
        keeps_constant set has fun {L ρ H} claims => ?_⟩
      obtain ⟨a, ws, pointer, found, c, cell, stored⟩ := knownNode_points claims node
      simp only [grinNodeTag, same] at stored
      simp only [exec, pointer, cell, Option.bind_some]
      split
      · next ws' read =>
        obtain rfl := fetched_iff.mp read
        have : ws' = ws := by
          revert stored
          cases tagOf tag <;> simp [storedCell, Cell.Later]
        exact .inr ⟨ws', rfl, this ▸ found⟩
      · exact .inl rfl
    · exact (Atom.fetch inside).correct set small
        (equation.trans (bind_eq known (bind_eq equal (Option.bind_fun_some _))))

/-- The rule that shares a node. The source allocates the node a second time. -/
theorem store_correct (set : Setting P P' Inv) (inside : ∀ v ∈ items (grinNodeFields n), ValueIn S v)
    (length : (items (grinNodeFields n)).length < limit) (scope : EnvIn env S) (small : Space S) :
    Correct P P' Inv E env S (.GrinStore n) := by
  have equation := simplifyExpr.eq_def env (.GrinStore n)
  obtain ⟨found, isKey, node⟩ := pointerKey_eq n
  have kept : knownPointer env n = some .Nothing → Correct P P' Inv E env S (.GrinStore n) := fun none =>
    (Atom.store inside length).correct set small (equation.trans (bind_eq none (Option.bind_fun_some _)))
  cases found with
  | none => exact kept (bind_eq isKey rfl)
  | some k =>
  have looked : knownPointer env n = some (maybe ((envPointers env).get pointerOrder k)) :=
    bind_eq isKey (scope.pointersGood.lookup pointer_orders)
  cases found : (envPointers env).get pointerOrder k with
  | none => exact kept (looked.trans (by rw [found]; rfl))
  | some y =>
    -- `y` points at an equal node.
    rw [found] at looked
    obtain rfl := node k rfl
    have node_at : ∀ {ρ H}, EnvOK P env ρ H → ∃ a ws, ρ (key y) = some (.loc a) ∧
        values P ρ (items (grinNodeFields (pointerNode k))) = some ws ∧
        H[a]? = some (.node (.con (nameOf (pairValue k).1) 0) ws) := by
      intro ρ H claims
      obtain ⟨a, ws, pointer, fields, c, cell, stored⟩ := claims.pointers k y found
      obtain rfl := stored
      exact ⟨a, ws, pointer, fields, cell⟩
    have only : ∀ k', In (Data.Set.Internal.singleton GrinVar y) k' ↔
        Occurs (items (.«:» (.GrinVarValue y) .«[]»)) k' := fun k' => in_single.trans occurs_var.symm
    clear kept
    refine ⟨.GrinConstant (.«:» (.GrinVarValue y) .«[]»), _, equation.trans (bind_eq looked rfl), good_constant (setIn_single (scope.pointers k y found).1) only,
      ?_, ?_, ?_⟩
    · intro L L' R ρ ρ' H H' _ _ claims conf envs
      obtain ⟨a, ws, pointer, fields, cell⟩ := node_at claims
      obtain ⟨w', pointer', rel⟩ := envs (key y) (in_single.mpr rfl) _ pointer
      match w', rel with
      | .loc b, r =>
        simp only [exec, fields, items, values, value, pointer']
        refine ⟨R.add H.length b, .add, conf.sub .add (conf.heap.share r cell trivial)
          (set.inv conf.inv (.append _ _)), .inr ⟨rfl, rfl⟩, trivial⟩
    · intro L ρ H ws H₁ _ claims result
      obtain ⟨a, vs, pointer, fields, cell⟩ := node_at claims
      simp only [exec, fields] at result
      cases result
      refine ⟨[.loc a], by simp [items, values, value, pointer],
        .inr ⟨_, _, _, rfl, rfl, rfl, ?_, .inr ⟨y, y, k, rfl, found, rfl⟩⟩⟩
      exact ⟨_, _, .con (nameOf (pairValue k).1) 0, vs, rfl, rfl, by simp [storedCell, pointerNode, grinNodeTag, tagOf],
        by rw [List.getElem?_append_left (List.getElem?_eq_some_iff.mp cell).1]; exact cell⟩
    · intro L ρ H _ claims _
      obtain ⟨a, vs, pointer, fields, cell⟩ := node_at claims
      simp only [exec, fields]
      exact .inr ⟨_, _, rfl⟩

theorem call_correct (set : Setting P P' Inv) (base : SameBase E env) (tables : Tables E)
    (isDirect : direct E f = true) (inside : ∀ v ∈ items vs, ValueIn S v) (small : Space S) :
    Correct P P' Inv E env S (.GrinCall rep f vs) := by
  refine (Atom.call isDirect inside).correct set small ?_
  simp only [direct, Bool.and_eq_true, Option.isNone_iff_eq_none] at isDirect
  have kept : inlineCall env .Tip rep f vs = some .Nothing := by
    rw [inlineCall.eq_def, base.unfoldings]
    exact bind_eq ((tables.unfoldings.lookup functionName_orders).trans (by rw [isDirect.1])) rfl
  rw [simplifyExpr.eq_def]
  exact bind_eq kept (Option.bind_fun_some _)

end Grin
