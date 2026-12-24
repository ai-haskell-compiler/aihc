import Grin.SimplifyCase

/-!
# The generated simplifier is correct

`simplifyExpr_correct`: for code in the class of `inFragment`, the generated
`simplifyExpr` gives a result. The result and the source have related
evaluations.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

variable {P P' : Program} {Inv : Heap → Prop} {E : Env}

/-! ## The statement -/

/-- The parts of the environment that no claim changes. -/
structure SameBase (E env : Env) : Prop where
  unfoldings : env.envUnfoldings = E.envUnfoldings
  workers : env.envBoxWorkers = E.envBoxWorkers
  constructors : env.envConstructors = E.envConstructors

/-- The form of the result `e'` with the free variables `fv`, for a source `e`
with the scope `S`. -/
structure Good (E : Env) (S : Scope) (e e' : GrinExpr) (fv : Hs.Set GrinVar) : Prop where
  /-- The free variables are in scope. -/
  inside : ∀ x, fv.Has x → key x ∈ S
  /-- The free variables include the operands. -/
  operands : ∀ S', (∀ x, fv.Has x → key x ∈ S') → OperandsIn S' e'
  /-- For a constant, there are no other free variables. -/
  exact : ∀ vs, e' = .GrinConstant vs → ∀ x, fv.Has x → (GHC.Internal.Foldable.foldMap freeValueVars vs).Has x
  call : ∀ rep f vs, e' = .GrinCall rep f vs → direct E f = true
  /-- The simplifier does not add a case. -/
  noCase : unboxedCase_isCaseValue e' = true → hasCase e = true

/-- The meaning of the result. All claims of `env` are about the source. -/
structure Keeps (P P' : Program) (Inv : Heap → Prop) (env : Env) (e e' : GrinExpr) (fv : Hs.Set GrinVar) :
    Prop where
  /-- The two evaluations end in the same way, with related results. -/
  related : ∀ {L L' R ρ ρ' H H'}, LevelRel P P' Inv L L' → LevelOK L → EnvOK P env ρ H → Conf P Inv R H H' →
    ERel R (In fv) ρ ρ' → Related P Inv R (exec P L ρ e H) (exec P' L' ρ' e' H')
  /-- The form of the result is true for the values of the source. -/
  learns : ∀ {L ρ H ws H₁}, LevelOK L → EnvOK P env ρ H → exec P L ρ e H = .ok ws H₁ → Learns P env ρ H₁ ws e'
  /-- When the result is a store or a constant, the source ends, and it only
  adds cells to the heap. The simplifier can thus remove it. -/
  quiet : ∀ {L ρ H}, LevelOK L → EnvOK P env ρ H → isPureExpression e' = true →
    exec P L ρ e H = .err ∨ ∃ ws extra, exec P L ρ e H = .ok ws (H ++ extra)

/-- The simplifier gives a correct result. -/
def Correct (P P' : Program) (Inv : Heap → Prop) (E env : Env) (S : Scope) (e : GrinExpr) : Prop :=
  ∃ e' fv, simplifyExpr env e = some (e', fv) ∧ Good E S e e' fv ∧ Keeps P P' Inv env e e' fv

/-! ## Expressions that the simplifier keeps -/

theorem values_inside (h : ∀ v ∈ vs, ValueIn S v) (has : (GHC.Internal.Foldable.foldMap freeValueVars vs).Has x) : key x ∈ S := by
  obtain ⟨v, member, has⟩ := Hs.Set.has_foldMap.mp has
  exact (h v member).inside has

theorem values_of_inside (h : ∀ x, (GHC.Internal.Foldable.foldMap freeValueVars vs).Has x → key x ∈ S) : ∀ v ∈ vs, ValueIn S v :=
  fun v member => .of_inside fun x has => h x (Hs.Set.has_foldMap.mpr ⟨v, member, has⟩)

/-- The class of the atomic expressions that the simplifier can keep. -/
inductive Kept (E : Env) (S : Scope) : GrinExpr → Prop
  | constant : (∀ v ∈ vs, ValueIn S v) → Kept E S (.GrinConstant vs)
  | store : (∀ v ∈ n.grinNodeFields, ValueIn S v) → Kept E S (.GrinStore n)
  | eval : ValueIn S v → Kept E S (.GrinEval .EvalUpdate rep v)
  | fetch : ValueIn S v → Kept E S (.GrinFetch tag v)
  | call : direct E f = true → (∀ v ∈ vs, ValueIn S v) → Kept E S (.GrinCall rep f vs)
  | prim : (∀ v ∈ vs, ValueIn S v) → Kept E S (.GrinPrimitiveCall rep name vs)

theorem Kept.good (h : Kept E S e) : Good E S e e (freeExprVars e) := by
  cases h with
  | constant h => rw [freeExprVars]; exact ⟨fun _ => values_inside h, fun _ => values_of_inside, by rintro _ ⟨⟩ _ has; exact has, by simp, by simp [unboxedCase_isCaseValue]⟩
  | store h => rw [freeExprVars, freeNodeVars]; exact ⟨fun _ => values_inside h, fun _ => values_of_inside, by simp, by simp, by simp [unboxedCase_isCaseValue]⟩
  | eval h => rw [freeExprVars]; exact ⟨fun _ => h.inside, fun _ _ => trivial, by simp, by simp, by simp [unboxedCase_isCaseValue]⟩
  | fetch h => rw [freeExprVars]; exact ⟨fun _ => h.inside, fun _ => .of_inside, by simp, by simp, by simp [unboxedCase_isCaseValue]⟩
  | call member h => rw [freeExprVars]; exact ⟨fun _ => values_inside h, fun _ _ => trivial, by simp, by simp [member], by simp [unboxedCase_isCaseValue]⟩
  | prim h => rw [freeExprVars]; exact ⟨fun _ => values_inside h, fun _ _ => trivial, by simp, by simp, by simp [unboxedCase_isCaseValue]⟩

theorem Kept.keeps (set : Setting P P' Inv) (h : Kept E S e) : Keeps P P' Inv env e e (freeExprVars e) where
  related levels ok _ conf envs := by
    refine atomic_related set levels ok conf envs ?_ fun x has => in_key.mpr has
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
    cases h <;> simp only [isPureExpression, Bool.false_eq_true] at pure <;> simp only [exec]
    · split
      · next ws _ => exact .inr ⟨ws, [], by simp⟩
      · exact .inl rfl
    · split
      · exact .inr ⟨_, _, rfl⟩
      · exact .inl rfl

theorem Kept.correct (set : Setting P P' Inv) (h : Kept E S e)
    (same : simplifyExpr env e = some (e, freeExprVars e)) : Correct P P' Inv E env S e :=
  ⟨e, _, same, h.good, h.keeps set⟩

/-! ## Expressions that become a constant -/

/-- The rule for `eval` in the generated code. -/
theorem simplifyExpr_eval (known : isEvaluated env v = true) (lifted : isLiftedRuntimeRep rep = true) :
    simplifyExpr env (.GrinEval mode rep v) = some (.GrinConstant [v], freeValueVars v) := by
  rw [simplifyExpr.eq_def]
  simp only [known, lifted]
  rfl

theorem evalWith_whnf {L : Level} (whnf : Whnf H w) : evalWith P L .EvalUpdate w H = .ok [w] H := by
  cases w with
  | lit l => rfl
  | loc a =>
    obtain ⟨tag, ws, cell⟩ := whnf
    simp [evalWith, forceWith, cell]

/-- The source gives the values of the constant, or a runtime error. -/
theorem keeps_constant (set : Setting P P' Inv) (scope : ∀ x, fv.Has x ↔ (GHC.Internal.Foldable.foldMap freeValueVars vs).Has x)
    (source : ∀ {L : Level} {ρ H}, EnvOK P env ρ H →
      exec P L ρ e H = .err ∨ ∃ ws, exec P L ρ e H = .ok ws H ∧ values P ρ vs = some ws) :
    Keeps P P' Inv env e (.GrinConstant vs) fv where
  related := by
    intro L L' R ρ ρ' H H' _ _ claims conf envs
    rcases source (L := L) claims with bad | ⟨ws, result, found⟩
    · rw [bad]; trivial
    · obtain ⟨ws', found', rel⟩ := values_related set conf envs (fun x has => in_key.mpr ((scope x).mpr has)) found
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

theorem good_constant (h : ∀ v ∈ vs, ValueIn S v) (scope : ∀ x, fv.Has x ↔ (GHC.Internal.Foldable.foldMap freeValueVars vs).Has x) :
    Good E S e (.GrinConstant vs) fv where
  inside x has := values_inside h ((scope x).mp has)
  operands _ h' := values_of_inside fun x has => h' x ((scope x).mpr has)
  exact _ same x has := by cases same; exact (scope x).mp has
  call := by simp
  noCase := by simp [unboxedCase_isCaseValue]

theorem one_scope {v : GrinValue} (x : GrinVar) : (freeValueVars v).Has x ↔ (GHC.Internal.Foldable.foldMap freeValueVars [v]).Has x := by
  simp

theorem eval_correct (set : Setting P P' Inv) (inside : ValueIn S v) :
    Correct P P' Inv E env S (.GrinEval .EvalUpdate rep v) := by
  by_cases applies : isEvaluated env v = true ∧ isLiftedRuntimeRep rep = true
  · refine ⟨_, _, simplifyExpr_eval applies.1 applies.2, good_constant (by simpa using inside) one_scope,
      keeps_constant set one_scope fun claims => .inr ?_⟩
    obtain ⟨w, found, whnf⟩ := isEvaluated_whnf claims applies.1
    exact ⟨[w], by simp [exec, found, evalWith_whnf whnf], by simp [values, found]⟩
  · refine (Kept.eval inside).correct set ?_
    rw [simplifyExpr.eq_def]
    simp only []
    repeat' split
    all_goals first
      | rfl
      | simp_all

theorem fetch_correct (set : Setting P P' Inv) (inside : ValueIn S v) (scope : EnvIn env S) :
    Correct P P' Inv E env S (.GrinFetch tag v) := by
  have equation := simplifyExpr.eq_def env (.GrinFetch tag v)
  simp only [] at equation
  split at equation
  · next tag' fields known =>
    split at equation
    · next equal =>
      obtain rfl := eq_of_beq equal
      refine ⟨_, _, equation, good_constant (knownNode_in scope known) fun _ => .rfl,
        keeps_constant set (fun _ => .rfl) fun {L ρ H} claims => ?_⟩
      obtain ⟨a, ws, pointer, found, c, cell, stored⟩ := knownNode_points claims known
      simp only [exec, pointer, cell, Option.bind_some]
      split
      · next ws' read =>
        obtain rfl := fetched_iff.mp read
        have : ws' = ws := by
          revert stored
          cases tag' <;> simp [storedCell, Cell.Later]
        exact .inr ⟨ws', rfl, this ▸ found⟩
      · exact .inl rfl
    · exact (Kept.fetch inside).correct set equation
  · exact (Kept.fetch inside).correct set equation

/-- The rule that shares a node. The source allocates the node a second time. -/
theorem store_correct (set : Setting P P' Inv) (inside : ∀ v ∈ n.grinNodeFields, ValueIn S v) (scope : EnvIn env S) :
    Correct P P' Inv E env S (.GrinStore n) := by
  have equation := simplifyExpr.eq_def env (.GrinStore n)
  simp only [] at equation
  split at equation
  · next y shared =>
    -- `y` points at an equal node.
    simp only [knownPointer, Option.bind_eq_bind, Option.bind_eq_some_iff] at shared
    obtain ⟨k, node, found⟩ := shared
    obtain rfl := pointerKey_node node
    have node_at : ∀ {ρ H}, EnvOK P env ρ H → ∃ a ws, ρ (key y) = some (.loc a) ∧
        values P ρ (pointerNode k).grinNodeFields = some ws ∧
        H[a]? = some (.node (.GrinConstructor k.1 0) ws) := by
      intro ρ H claims
      obtain ⟨a, ws, pointer, fields, c, cell, stored⟩ := claims.pointers k y found
      obtain rfl := stored
      exact ⟨a, ws, pointer, fields, cell⟩
    have only : ∀ x, (Hs.Set.singleton y).Has x ↔ (GHC.Internal.Foldable.foldMap freeValueVars [.GrinVarValue y]).Has x := by
      simp [freeValueVars]
    refine ⟨_, _, equation, good_constant ?_ only, ?_, ?_, ?_⟩
    · intro v member
      obtain rfl := List.mem_singleton.mp member
      exact (scope.pointers k y found).1
    · intro L L' R ρ ρ' H H' _ _ claims conf envs
      obtain ⟨a, ws, pointer, fields, cell⟩ := node_at claims
      obtain ⟨w', pointer', rel⟩ := envs (key y) ⟨y, by simp, rfl⟩ _ pointer
      match w', rel with
      | .loc b, r =>
        simp only [exec, fields, values, value, pointer']
        refine ⟨R.add H.length b, .add, conf.sub .add (conf.heap.share r cell trivial)
          (set.inv conf.inv (.append _ _)), .inr ⟨rfl, rfl⟩, trivial⟩
    · intro L ρ H ws H₁ _ claims result
      obtain ⟨a, vs, pointer, fields, cell⟩ := node_at claims
      simp only [exec, fields] at result
      cases result
      refine ⟨[.loc a], by simp [values, value, pointer], .inr ⟨_, _, _, rfl, rfl, rfl, ?_, .inr ⟨y, y, k, rfl, found, rfl⟩⟩⟩
      exact ⟨_, _, .GrinConstructor k.1 0, vs, rfl, rfl, by simp [storedCell, pointerNode],
        by rw [List.getElem?_append_left (List.getElem?_eq_some_iff.mp cell).1]; exact cell⟩
    · intro L ρ H _ claims _
      obtain ⟨a, vs, pointer, fields, cell⟩ := node_at claims
      simp only [exec, fields]
      exact .inr ⟨_, _, rfl⟩
  · exact (Kept.store inside).correct set equation

theorem call_correct (set : Setting P P' Inv) (base : SameBase E env) (isDirect : direct E f = true)
    (inside : ∀ v ∈ vs, ValueIn S v) : Correct P P' Inv E env S (.GrinCall rep f vs) := by
  refine (Kept.call isDirect inside).correct set ?_
  simp only [direct, Bool.and_eq_true, Option.isNone_iff_eq_none] at isDirect
  have kept : inlineCall env Hs.Set.empty rep f vs = some none := by
    rw [inlineCall.eq_def, base.unfoldings, isDirect.1]
    rfl
  rw [simplifyExpr.eq_def]
  simp only [kept]
  rfl

/-! ## The bind -/

theorem unboxedCall_none (base : SameBase E env) (good : Good E S e e' fv) : unboxedCall env xs e' body = none := by
  unfold unboxedCall
  split
  · next name _ =>
    have := good.call _ name _ rfl
    simp only [direct, Bool.and_eq_true, Option.isNone_iff_eq_none] at this
    simp only [base.workers, this.2]
    split <;> rfl
  · rfl

theorem unboxedCase_none (base : SameBase E env) (good : Good E S e e' fv)
    (other : (hasCase e && unboxes E xs body) = false) : unboxedCase env xs e' body = some none := by
  unfold unboxedCase
  split
  · repeat' split
    all_goals first
      | rfl
      | skip
    all_goals
      exfalso
      have := good.noCase ‹_›
      simp_all [unboxes, base.constructors]
  · rfl

theorem smallCall_false (inside : inFragment E S body = true) : distributeCaseCall_smallCall x n body = false := by
  induction h : sizeOf body using Nat.strongRecOn generalizing body S n with
  | _ size ih =>
    unfold distributeCaseCall_smallCall
    split
    · rfl
    · split
      · simp [inFragment] at inside
      · simp only [inFragment, Bool.and_eq_true] at inside
        rw [ih _ (by simp at h; omega) inside.1.2 rfl]
        simp
      · rfl

theorem bindResults_base (base : SameBase E env) : SameBase E (bindResults env xs e) := by
  have knows : ∀ {x n env}, SameBase E env → SameBase E (know x n env) := by
    intro x n env base
    constructor <;> simp only [know] <;> repeat' split
    all_goals first | exact base.unfoldings | exact base.workers | exact base.constructors
  have forgotten : ∀ {xs}, SameBase E (forget xs env) := ⟨base.unfoldings, base.workers, base.constructors⟩
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added
  cases added with
  | nothing => exact forgotten
  | store | copyKnown | fetch => exact knows forgotten
  | copyEvaluated | eval => exact ⟨base.unfoldings, base.workers, base.constructors⟩

theorem altAdded_base (base : SameBase E env) (added : AltAdded env v binder alternative env') : SameBase E env' := by
  have knows : ∀ {x n env}, SameBase E env → SameBase E (know x n env) := by
    intro x n env base
    constructor <;> simp only [know] <;> repeat' split
    all_goals first | exact base.unfoldings | exact base.workers | exact base.constructors
  have forgotten : ∀ {xs}, SameBase E (forget xs env) := ⟨base.unfoldings, base.workers, base.constructors⟩
  cases added with
  | nothing => exact base
  | node => unfold matchedVars; cases v <;> simp only [List.foldl] <;> first | exact knows (knows forgotten) | exact knows forgotten
  | evaluated =>
    unfold matchedVars; cases v <;> simp only [List.foldl] <;> exact ⟨base.unfoldings, base.workers, base.constructors⟩

/-- Equal operands have equal values. The test ignores the runtime
representation of a variable, and the value of a variable does so, too. -/
theorem value_beq {v w : GrinValue} (same : (v == w) = true) : value P ρ v = value P ρ w := by
  change v.beq w = true at same
  cases v <;> cases w <;> simp only [GrinValue.beq, Bool.false_eq_true] at same
  · exact congrArg ρ (beq_eq.mp same)
  · rw [eq_of_beq same]
  · rw [eq_of_beq same]

theorem values_beq : ∀ {vs ws : List GrinValue}, (vs == ws) = true → values P ρ vs = values P ρ ws
  | [], [], _ => rfl
  | [], _ :: _, same | _ :: _, [], same => by simp at same
  | v :: vs, w :: ws, same => by
    rw [List.cons_beq_cons, Bool.and_eq_true] at same
    simp only [values, value_beq same.1, values_beq same.2]

/-- The operands of a constant that is equal to the binders. -/
inductive Binders : List GrinValue → List GrinVar → Prop
  | nil : Binders [] []
  | cons : key y = key x → Binders vs xs → Binders (.GrinVarValue y :: vs) (x :: xs)

theorem constant_beq {e : GrinExpr} (same : (e == .GrinConstant (xs.map .GrinVarValue)) = true) :
    ∃ us, e = .GrinConstant us ∧ Binders us xs := by
  change e.beq _ = true at same
  cases e <;> simp only [GrinExpr.beq, Bool.false_eq_true] at same
  next us =>
  refine ⟨us, rfl, ?_⟩
  induction us generalizing xs with
  | nil => cases xs with
    | nil => exact .nil
    | cons => simp at same
  | cons u us ih =>
    cases xs with
    | nil => simp at same
    | cons x xs =>
      rw [List.map_cons, List.cons_beq_cons, Bool.and_eq_true] at same
      have first := same.1
      change u.beq _ = true at first
      cases u <;> simp only [GrinValue.beq, Bool.false_eq_true] at first
      exact .cons (beq_eq.mp first) (ih same.2)

theorem Binders.values (h : Binders us xs) : ∀ ρ, values P ρ us = Grin.values P ρ (xs.map .GrinVarValue) := by
  intro ρ
  induction h with
  | nil => rfl
  | cons same _ ih => simp [Grin.values, value, same, ih]

theorem Binders.scope (h : Binders us xs) (has : (GHC.Internal.Foldable.foldMap freeValueVars us).Has y) : ∃ x ∈ xs, key x = key y := by
  induction h with
  | nil => simp at has
  | cons same _ ih =>
    simp only [Hs.Set.has_foldMap, List.mem_cons, exists_eq_or_imp] at has ih ⊢
    rcases has with has | has
    · obtain ⟨z, one, same'⟩ := has_freeValueVars.mp has
      cases one
      exact .inl (same.symm.trans same')
    · exact .inr (ih has)

/-- `bindSimplified` keeps the behavior of the bind. -/
theorem bindSimplified_correct (set : Setting P P' Inv) (scope : EnvIn env S) (fresh : Fresh S xs)
    (good₁ : Good E S e e₁ fv₁) (good₂ : Good E (S.add xs) body body₁ fv₂)
    (keeps₁ : Keeps P P' Inv env e e₁ fv₁) (keeps₂ : Keeps P P' Inv (bindResults env xs e₁) body body₁ fv₂) :
    ∃ e' fv, bindSimplified xs (e₁, fv₁) (body₁, fv₂) = (e', fv) ∧ Good E S (.GrinBind xs e body) e' fv ∧
      Keeps P P' Inv env (.GrinBind xs e body) e' fv := by
  have operands : OperandsIn S e₁ := good₁.operands S good₁.inside
  have shrink : ∀ x, fv₂.Has x → (∀ y ∈ xs, key y ≠ key x) → key x ∈ S := by
    intro x has other
    rcases List.mem_append.mp (good₂.inside x has) with bound | member
    · obtain ⟨y, member, same⟩ := List.mem_map.mp bound
      exact absurd same (other y member)
    · exact member
  -- The claims after the first expression.
  have claims₂ : ∀ {L ρ H ws H₁}, LevelOK L → EnvOK P env ρ H → exec P L ρ e H = .ok ws H₁ →
      xs.length = ws.length → EnvOK P (bindResults env xs e₁) (ρ.bind xs ws) H₁ :=
    fun ok claims result length => bindResults_ok (claims.later (exec_later set.keeps ok e result)) scope fresh
      operands (keeps₁.learns ok claims result) length
  -- The two parts of an evaluation.
  have parts : ∀ {L ρ H ws H₂}, exec P L ρ (.GrinBind xs e body) H = .ok ws H₂ → ∃ ws₁ H₁,
      exec P L ρ e H = .ok ws₁ H₁ ∧ xs.length = ws₁.length ∧ exec P L (ρ.bind xs ws₁) body H₁ = .ok ws H₂ := by
    intro L ρ H ws H₂ result
    rw [exec] at result
    obtain ⟨ws₁, H₁, first, second⟩ := andThen_ok result
    split at second
    · next length => exact ⟨ws₁, H₁, first, length, second⟩
    · simp at second
  have quiet₂ : ∀ {L ρ H}, LevelOK L → EnvOK P env ρ H → isPureExpression e₁ = true → isPureExpression body₁ = true →
      exec P L ρ (.GrinBind xs e body) H = .err ∨
        ∃ ws extra, exec P L ρ (.GrinBind xs e body) H = .ok ws (H ++ extra) := by
    intro L ρ H ok claims pure₁ pure₂
    rw [exec]
    rcases keeps₁.quiet ok claims pure₁ with bad | ⟨ws, extra, result⟩
    · exact .inl (by rw [bad]; rfl)
    · simp only [result, Res.andThen]
      split
      · next length =>
        rcases keeps₂.quiet ok (claims₂ ok claims result length) pure₂ with bad | ⟨ws₂, extra₂, result₂⟩
        · exact .inl bad
        · exact .inr ⟨ws₂, extra ++ extra₂, by rw [result₂, List.append_assoc]⟩
      · exact .inl rfl
  simp only [bindSimplified]
  split
  · -- The body does not use the value, and the value has no effect.
    next unused =>
    simp only [Bool.and_eq_true, Bool.not_eq_eq_eq_not, Bool.not_true, Hs.any_eq, List.any_eq_false] at unused
    obtain ⟨pure, unused⟩ := unused
    have other : ∀ x, fv₂.Has x → ∀ y ∈ xs, key y ≠ key x := fun x has y member same =>
      unused y member (has_key has same.symm)
    have outside : ∀ x, fv₂.Has x → key x ∈ S := fun x has => shrink x has (other x has)
    refine ⟨_, _, rfl, ⟨outside, good₂.operands, good₂.exact, good₂.call, fun isCase => by
      simp [hasCase, good₂.noCase isCase]⟩, ?_, ?_, ?_⟩
    · intro L L' R ρ ρ' H H' levels ok claims conf envs
      rw [exec]
      rcases keeps₁.quiet ok claims pure with bad | ⟨ws, extra, result⟩
      · rw [bad]; trivial
      · simp only [result, Res.andThen]
        split
        · next length =>
          refine keeps₂.related levels ok (claims₂ ok claims result length)
            (conf.sub (.refl _) (conf.heap.append extra) (set.inv conf.inv (.append _ _))) ?_
          rintro _ ⟨x, has, rfl⟩ w found
          rw [Rho.bind_other (other x has)] at found
          exact envs _ ⟨x, has, rfl⟩ w found
        · trivial
    · intro L ρ H ws H₂ ok claims result
      obtain ⟨ws₁, H₁, first, length, second⟩ := parts result
      have learned := keeps₂.learns ok (claims₂ ok claims first length) second
      have inScope := good₂.operands S outside
      -- The binders are not in the operands of the body.
      cases body₁ <;> try trivial
      case GrinConstant vs =>
        obtain ⟨ws₀, found, same⟩ := learned
        rw [values_fresh fresh inScope] at found
        refine ⟨ws₀, found, same.imp id ?_⟩
        rintro ⟨v, w, w₀, rfl, one, one', twin, familiar⟩
        refine ⟨v, w, w₀, rfl, one, one', twin, familiar.outside pure ?_⟩
        rintro x member y rfl same
        exact fresh.2 x member (same ▸ inScope _ (.head _))
      case GrinStore n =>
        obtain ⟨a, vs, one, fields, node⟩ := learned
        exact ⟨a, vs, one, (values_fresh fresh inScope).symm.trans fields, node⟩
      case GrinFetch =>
        obtain ⟨a, pointer, node⟩ := learned
        exact ⟨a, (value_fresh fresh inScope).symm.trans pointer, node⟩
    · exact fun ok claims pure₂ => quiet₂ ok claims pure pure₂
  · split
    · -- The body only gives the binders.
      next same =>
      obtain ⟨us, rfl, binders⟩ := constant_beq (Hs.map_eq .. ▸ same)
      have onlyBinders : ∀ x, fv₂.Has x → ∃ y ∈ xs, key y = key x := fun x has =>
        binders.scope (good₂.exact us rfl x has)
      refine ⟨_, _, rfl, ⟨good₁.inside, good₁.operands, good₁.exact, good₁.call, fun isCase => by
        simp [hasCase, good₁.noCase isCase]⟩, ?_, ?_, ?_⟩
      · intro L L' R ρ ρ' H H' levels ok claims conf envs
        have first := keeps₁.related levels ok claims conf envs
        rw [exec]
        cases source : exec P L ρ e H with
        | err => trivial
        | timeout =>
          rw [source] at first
          cases target : exec P' L' ρ' e₁ H' <;> simp only [target, Related] at first
          trivial
        | ok ws H₁ =>
          rw [source] at first
          cases target : exec P' L' ρ' e₁ H' <;> simp only [target, Related] at first
          next ws' H₁' =>
          obtain ⟨R₁, more, conf₁, results⟩ := first
          simp only [Res.andThen]
          split
          · next length =>
            have second := keeps₂.related (ρ' := Rho.empty.bind xs ws') levels ok (claims₂ ok claims source length)
              conf₁ (by
                rintro _ ⟨x, has, rfl⟩ w found
                refine Rho.bind_related results length (fun none => ?_) w found
                obtain ⟨y, member, same⟩ := onlyBinders x has
                exact absurd same (none y member))
            have target' : exec P' L' (Rho.empty.bind xs ws') (.GrinConstant us) H₁' = .ok ws' H₁' := by
              rw [exec, binders.values, values_bound fresh.1 (length.trans results.length)]
            rw [target'] at second
            exact second.sub more
          · trivial
      · intro L ρ H ws H₂ ok claims result
        obtain ⟨ws₁, H₁, first, length, second⟩ := parts result
        have learned₁ := (keeps₁.learns ok claims first).later (exec_later set.keeps ok body second)
        obtain ⟨ws₀, found, same⟩ := keeps₂.learns ok (claims₂ ok claims first length) second
        rw [binders.values, values_bound fresh.1 length] at found
        cases found
        rcases same with rfl | ⟨v, w, w₁, rfl, rfl, rfl, twin, familiar⟩
        · exact learned₁
        · -- The result is a twin of the value of the binder.
          cases binders with
          | @cons y x _ _ sameKey rest =>
          cases rest
          rcases familiar.binder sameKey.symm scope operands fresh with ⟨n, rfl⟩ | ⟨v, rfl, familiar'⟩
          · obtain ⟨a, vs, one, fields, node⟩ := learned₁
            cases one
            obtain ⟨a', _, _, _, rfl, _⟩ := id twin
            exact ⟨a', vs, rfl, fields, twin.node node⟩
          · obtain ⟨ws₀, found, rest⟩ := learned₁
            refine ⟨ws₀, found, .inr ?_⟩
            rcases rest with rfl | ⟨v', w', w₀, one, one', rfl, twin', _⟩
            · exact ⟨v, w, w₁, rfl, rfl, rfl, twin, familiar'⟩
            · cases one'
              exact ⟨v, w, w₀, rfl, rfl, rfl, twin.trans twin', familiar'⟩
      · exact fun ok claims pure => quiet₂ ok claims pure rfl
    · -- The bind stays.
      refine ⟨_, _, rfl, ⟨?_, fun _ _ => trivial, by simp, by simp, fun isCase => ?_⟩, ?_, fun _ _ _ => trivial, ?_⟩
      · intro x has
        rcases Hs.Set.has_append.mp has with has | has
        · exact good₁.inside x has
        · simp only [Hs.Set.has_difference, Hs.Set.has_fromList, compare_eq, not_exists, not_and] at has
          exact shrink x has.1 has.2
      · simp only [unboxedCase_isCaseValue] at isCase
        simp [hasCase, good₂.noCase isCase]
      · intro L L' R ρ ρ' H H' levels ok claims conf envs
        rw [exec, exec]
        refine .andThen (keeps₁.related levels ok claims conf
          (envs.sub (fun k ⟨x, has, same⟩ => ⟨x, Hs.Set.has_append.mpr (.inl has), same⟩) (.refl _))) ?_
        intro ws ws' H₁ H₁' R₁ result _ more conf results
        rw [← results.length]
        split
        · next length =>
          refine keeps₂.related levels ok (claims₂ ok claims result length) conf (ERel.bind ?_ results length)
          exact envs.sub (fun k ⟨x, has, same⟩ => ⟨x, Hs.Set.has_append.mpr (.inr has), same⟩) more
        · trivial
      · simp [isPureExpression]

/-! ## The case -/

theorem mapM_pairs {f : α → Option β} (h : ∀ x ∈ xs, ∃ y, f x = some y ∧ Q x y) :
    ∃ ys, List.mapM f xs = some ys ∧ Pairs Q xs ys := by
  induction xs with
  | nil => exact ⟨[], rfl, trivial⟩
  | cons x xs ih =>
    obtain ⟨y, first, one⟩ := h x (.head _)
    obtain ⟨ys, rest, all⟩ := ih fun z member => h z (.tail _ member)
    exact ⟨y :: ys, by simp [List.mapM_cons, first, rest], one, all⟩

theorem Pairs.map {g : β → γ} (h : Pairs Q xs ys) (step : ∀ x y, x ∈ xs → y ∈ ys → Q x y → Q' x (g y)) :
    Pairs Q' xs (ys.map g) := by
  induction xs generalizing ys with
  | nil => cases ys <;> first | trivial | exact h.elim
  | cons x xs ih =>
    cases ys with
    | nil => exact h.elim
    | cons y ys =>
      exact ⟨step _ _ (.head _) (.head _) h.1, ih h.2 fun x y m m' => step x y (.tail _ m) (.tail _ m')⟩

theorem Pairs.right (h : Pairs Q xs ys) (member : y ∈ ys) : ∃ x ∈ xs, Q x y := by
  induction xs generalizing ys with
  | nil =>
    cases ys with
    | nil => simp at member
    | cons => exact h.elim
  | cons x xs ih =>
    cases ys with
    | nil => exact h.elim
    | cons z ys =>
      cases member with
      | head => exact ⟨x, .head _, h.1⟩
      | tail _ member => exact let ⟨x, inside, q⟩ := ih h.2 member; ⟨x, .tail _ inside, q⟩

theorem matchAlt_length (h : matchAlt w i alternative = some fields)
    (plain : (∀ name arity, alternative.grinAltCon ≠ .GrinDataAlt name arity) → alternative.grinAltBinders = []) :
    alternative.grinAltBinders.length = fields.length := by
  obtain ⟨con, xs, rhs⟩ := alternative
  simp only at plain ⊢
  cases con with
  | GrinDefaultAlt => simp [matchAlt] at h; simp [← h]
  | GrinLitAlt l =>
    obtain rfl := plain (by simp)
    cases i with
    | lit l' => simp [matchAlt] at h; simp [h.2]
    | node => simp [matchAlt] at h
  | GrinDataAlt name arity =>
    unfold matchAlt at h
    simp only [] at h
    split at h <;> simp_all
    obtain ⟨⟨_, length⟩, rfl⟩ := h
    exact length.symm

/-- A simplified alternative. -/
structure AltKeeps (P P' : Program) (Inv : Heap → Prop) (E env : Env) (S : Scope) (v : GrinValue) (binder : GrinVar)
    (alternative : GrinAlt) (result : GrinAlt × Hs.Set GrinVar) : Prop where
  con : result.1.grinAltCon = alternative.grinAltCon
  binders : result.1.grinAltBinders = alternative.grinAltBinders
  rhs : ∃ env' fv, AltAdded env v binder alternative env' ∧
    result.2 = Hs.Set.difference fv (Hs.Set.fromList (binder :: alternative.grinAltBinders)) ∧
    (∀ x, fv.Has x → key x ∈ (S.add [binder]).add alternative.grinAltBinders) ∧
    Keeps P P' Inv env' alternative.grinAltRhs result.1.grinAltRhs fv

/-- The general rule: the simplifier changes each alternative. -/
theorem alternatives_correct (set : Setting P P' Inv) (scope : EnvIn env S)
    (inside : inFragment E S (.GrinCase v binder alternatives) = true)
    (notSelected : selectAlternative env v binder alternatives = none)
    (each : ∀ alternative ∈ alternatives, ∀ env', AltAdded env v binder alternative env' →
      Correct P P' Inv E env' ((S.add [binder]).add alternative.grinAltBinders) alternative.grinAltRhs) :
    Correct P P' Inv E env S (.GrinCase v binder alternatives) := by
  simp only [inFragment, Bool.and_eq_true, decide_eq_true_eq, altsInFragment_iff] at inside
  obtain ⟨⟨scrutinee, fresh⟩, plain, last⟩ := inside
  obtain ⟨results, all, pairs⟩ := mapM_pairs (f := simplifyAlternative env v binder)
    (Q := AltKeeps P P' Inv E env S v binder) (xs := alternatives) (by
      intro alternative member
      obtain ⟨env', added, equation⟩ := simplifyAlternative_added (env := env) (v := v) (binder := binder)
        (alternative := alternative)
      obtain ⟨rhs, fv, result, good, keeps⟩ := each alternative member env' added
      exact ⟨_, equation _ _ result, rfl, rfl, env', fv, added, rfl, good.inside, keeps⟩)
  -- The result with a case.
  have related : ∀ {L L' R ρ ρ' H H'}, LevelRel P P' Inv L L' → LevelOK L → EnvOK P env ρ H → Conf P Inv R H H' →
      ERel R (In (freeValueVars v ++ GHC.Internal.Foldable.foldMap Prod.snd results)) ρ ρ' →
      Related P Inv R (exec P L ρ (.GrinCase v binder alternatives) H)
        (exec P' L' ρ' (.GrinCase v binder (results.map Prod.fst)) H') := by
    intro L L' R ρ ρ' H H' levels ok claims conf envs
    rw [exec, exec]
    split
    · next w found =>
      obtain ⟨w', found', rel⟩ := value_related set conf envs
        (fun x has => in_key.mpr (Hs.Set.has_append.mpr (.inl has))) found
      simp only [found']
      split
      · next i seen =>
        obtain ⟨i', seen', inspected⟩ := inspect_related conf.heap rel seen
        simp only [seen']
        refine execAlts_related rel inspected (pairs.map fun alternative result member member' keeps => ?_)
        obtain ⟨con, binders, env', fv, added, free, _, keeps⟩ := keeps
        refine ⟨con, binders, fun fields fields' matched fieldsRel => ?_⟩
        have altIn := plain alternative member
        have length : alternative.grinAltBinders.length = fields.length := matchAlt_length matched altIn.plain
        refine keeps.related levels ok (altAdded_ok claims scope scrutinee fresh altIn found seen matched added)
          conf ?_
        have bound : ERel R (In fv) (ρ.bind (binder :: alternative.grinAltBinders) (w :: fields))
            (ρ'.bind (binder :: alternative.grinAltBinders) (w' :: fields')) := by
          refine ERel.bind (envs.sub ?_ (.refl _)) ⟨rel, fieldsRel⟩ (by simp [length])
          rintro k ⟨x, has, same⟩
          exact ⟨x, Hs.Set.has_append.mpr (.inr (Hs.Set.has_foldMap.mpr ⟨result, member', free ▸ has⟩)), same⟩
        exact bound
      · trivial
    · trivial
  have equation := simplifyExpr.eq_def env (.GrinCase v binder alternatives)
  simp only [notSelected, all] at equation
  refine ⟨_, _, equation, ⟨?_, ?_, ?_, ?_, fun _ => rfl⟩, ?_, ?_, ?_⟩
  · intro x has
    rcases Hs.Set.has_append.mp has with has | has
    · exact scrutinee.inside has
    · obtain ⟨result, member, has⟩ := Hs.Set.has_foldMap.mp has
      obtain ⟨alternative, _, _, _, _, fv, _, free, scope', _⟩ := pairs.right member
      rw [free] at has
      simp only [Hs.Set.has_difference, Hs.Set.has_fromList, compare_eq, not_exists, not_and, List.mem_cons,
        forall_eq_or_imp] at has
      have := scope' x has.1
      simp only [Scope.add, List.map_cons, List.map_nil, List.mem_append, List.mem_map, List.mem_cons,
        List.not_mem_nil, or_false] at this
      rcases this with ⟨y, member, same⟩ | same | inside
      · exact absurd same (has.2.2 y member)
      · exact absurd same.symm has.2.1
      · exact inside
  · intro S' _; split <;> trivial
  · intro vs; split <;> intro same <;> cases same
  · intro rep f vs; split <;> intro same <;> cases same
  · intro L L' R ρ ρ' H H' levels ok claims conf envs
    have general := related levels ok claims conf envs
    split
    · next rhs one =>
      -- The simplified case has only a default alternative.
      rw [Hs.map_eq] at one
      rw [one] at general
      cases found : value P ρ v with
      | none => simp only [exec, found]; trivial
      | some w =>
        cases seen : inspect H w with
        | none => simp only [exec, found, seen]; trivial
        | some i =>
          obtain ⟨w', found', rel⟩ := value_related set conf envs
            (fun x has => in_key.mpr (Hs.Set.has_append.mpr (.inl has))) found
          obtain ⟨i', seen', _⟩ := inspect_related conf.heap rel seen
          rw [exec_default found' seen']
          exact general
    · rw [Hs.map_eq]; exact general
  · intro L ρ H ws H₁ _ _ _; split <;> trivial
  · intro L ρ H _ _ pure; revert pure; split <;> simp [isPureExpression, bindCopies, Hs.foldr_eq]

/-- A case without alternatives is a runtime error, so the simplifier removes
the body of the bind. -/
theorem failure_correct (inside : inFragment E S e = true) (failure : isMatchFailure e = true) :
    Correct P P' Inv E env S (.GrinBind xs e body) := by
  unfold isMatchFailure at failure
  split at failure
  · next v binder =>
    have bad : ∀ {L : Level} {ρ H}, exec P L ρ (.GrinBind xs (.GrinCase v binder []) body) H = .err := by
      intro L ρ H
      rw [exec, exec]
      split
      · split <;> rfl
      · rfl
    simp only [inFragment, Bool.and_eq_true, decide_eq_true_eq] at inside
    refine ⟨.GrinCase v binder [], freeExprVars (.GrinCase v binder []), ?_,
      ⟨fun x has => ?_, fun _ _ => trivial, by simp, by simp, fun _ => rfl⟩, ?_, ?_, ?_⟩
    · have never : ∀ {f}, distributeCaseCall env f binder [] body = false := by
        simp [distributeCaseCall, Hs.any_eq]
      rw [simplifyExpr.eq_def]
      simp only [isMatchFailure]
      split
      · next same =>
        cases same
        simp only [never]
        rfl
      · rfl
    · rw [freeExprVars] at has
      simp only [Hs.Set.has_append, Hs.Set.has_foldMap, List.not_mem_nil, false_and, exists_false, or_false] at has
      exact inside.1.1.inside has
    · intros; rw [bad]; trivial
    · intro _ _ _ _ _ _ _ result; rw [bad] at result; cases result
    · intros; exact .inl bad
  · simp at failure

/-! ## The theorem -/

/-- The generated `simplifyExpr` gives a correct result for each expression in
the class. -/
theorem simplifyExpr_correct (set : Setting P P' Inv) : ∀ {e S env}, inFragment E S e = true → SameBase E env →
    EnvIn env S → Correct P P' Inv E env S e := by
  intro e
  induction h : weight e using Nat.strongRecOn generalizing e with
  | _ size ih =>
    intro S env inside base scope
    have whole := inside
    unfold inFragment at inside
    split at inside <;> simp only [Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq, reduceCtorEq,
      Bool.not_eq_eq_eq_not, Bool.not_true] at inside
    · exact (Kept.constant inside).correct set (by rw [simplifyExpr.eq_def]; rfl)
    · exact (Kept.prim inside).correct set (by rw [simplifyExpr.eq_def]; rfl)
    · exact store_correct set inside scope
    · exact eval_correct set inside
    · exact fetch_correct set inside scope
    · exact call_correct set base inside.1 inside.2
    · next xs e body =>
      obtain ⟨⟨⟨first, fresh⟩, second⟩, other⟩ := inside
      simp only [weight] at h
      obtain ⟨e₁, fv₁, simplified₁, good₁, keeps₁⟩ := ih _ (by omega) rfl first base scope
      obtain ⟨body₁, fv₂, simplified₂, good₂, keeps₂⟩ := ih _ (by omega) rfl second
        (bindResults_base (xs := xs) (e := e₁) base) (bindResults_in scope (good₁.operands S good₁.inside))
      obtain ⟨e', fv, result, good, keeps⟩ := bindSimplified_correct set scope fresh good₁ good₂ keeps₁ keeps₂
      have equation := simplifyExpr.eq_def env (.GrinBind xs e body)
      -- The general rule for a bind.
      by_cases failure : isMatchFailure e = true
      · -- A case without alternatives.
        exact failure_correct first failure
      · refine ⟨e', fv, ?_, good, keeps⟩
        rw [equation]
        have small : ∀ {f b alternatives}, distributeCaseCall env f b alternatives body = false := by
          intro f b alternatives
          simp [distributeCaseCall, smallCall_false second]
        clear equation
        cases e <;> try simp only [inFragment, Bool.false_eq_true] at first
        all_goals
          simp [failure, small, simplified₁, simplified₂, unboxedCall_none base good₁,
            unboxedCase_none base good₁ other, result]
        split <;> simp
    · next v binder alternatives =>
      cases selected : selectAlternative env v binder alternatives with
      | some e =>
        -- The scrutinee is known.
        obtain ⟨inside', less, same⟩ := selectAlternative_correct (P := P) (L := ⟨fun _ _ _ => .err, fun _ _ => .err⟩)
          whole scope selected
        obtain ⟨e', fv, result, good, keeps⟩ := ih _ (h ▸ less) rfl inside' base scope
        have same : ∀ {L : Level} {ρ H}, EnvOK P env ρ H →
            exec P L ρ (.GrinCase v binder alternatives) H = exec P L ρ e H :=
          (selectAlternative_correct whole scope selected).2.2
        refine ⟨e', fv, ?_, ⟨good.inside, good.operands, good.exact, good.call, fun _ => rfl⟩, ?_, ?_, ?_⟩
        · rw [simplifyExpr.eq_def]
          simp only [selected]
          exact result
        · exact fun levels ok claims conf envs => same claims ▸ keeps.related levels ok claims conf envs
        · exact fun ok claims result => keeps.learns ok claims (same claims ▸ result)
        · exact fun ok claims pure => same claims ▸ keeps.quiet ok claims pure
      | none =>
        refine alternatives_correct set scope whole selected fun alternative member env' added => ?_
        rw [altsInFragment_iff] at inside
        have := altWeight_le member
        simp only [weight] at h
        exact ih _ (by omega) rfl (inside.2.1 alternative member).rhs (altAdded_base base added)
          (altAdded_in scope inside.1.1 added)

end Grin
