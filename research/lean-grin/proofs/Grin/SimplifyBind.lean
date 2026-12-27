import Grin.BindRules

/-!
# The rule for a bind

`bindSimplified_correct`: the generated `bindSimplified` keeps the behavior of
the bind, when the two parts are correct.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P P' : Program} {Inv : Heap → Prop} {E : Env}

/-! ## The test for a constant of the binders -/

/-- The operands of a constant that is equal to the binders. The test ignores
the runtime representation of a variable, and the value of a variable does so,
too. -/
inductive Binders : List GrinValue → List GrinVar → Prop
  | nil : Binders [] []
  | cons : key y = key x → Binders vs xs → Binders (.GrinVarValue y :: vs) (x :: xs)

theorem binders_eq : ∀ {us : GHC.Types.«[]» GrinValue} {xs : List GrinVar}, ∃ answer,
    GHC.Internal.Classes.«$fEqList$c==» GrinValue «$fEqGrinValue» us (haskell (xs.map .GrinVarValue)) = some (boolean answer) ∧
      (answer = true → Binders (items us) xs)
  | .«[]», [] => ⟨true, by rw [GHC.Internal.Classes.«$fEqList$c==».eq_def]; rfl, fun _ => .nil⟩
  | .«[]», _ :: _ => ⟨false, by rw [GHC.Internal.Classes.«$fEqList$c==».eq_def]; rfl, by simp⟩
  | .«:» _ _, [] => ⟨false, by rw [GHC.Internal.Classes.«$fEqList$c==».eq_def]; rfl, by simp⟩
  | .«:» u us, x :: xs => by
    obtain ⟨answer, eq, reason⟩ := binders_eq (us := us) (xs := xs)
    rw [GHC.Internal.Classes.«$fEqList$c==».eq_def]
    cases u with
    | GrinVarValue y =>
      cases same : «$fEqGrinVar$c==» y x with
      | False => exact ⟨false, bind_eq (x := .False) (congrArg some same) rfl, by simp⟩
      | True =>
        refine ⟨answer, ?_, fun h => .cons ((varEq_iff _ _).mp same) (reason h)⟩
        refine bind_eq (x := .True) (congrArg some same) ?_
        exact eq
    | GrinGlobalValue => exact ⟨false, bind_eq (x := .False) rfl rfl, by simp⟩
    | GrinLitValue => exact ⟨false, bind_eq (x := .False) rfl rfl, by simp⟩

theorem constant_eq (e : GrinExpr) (xs : List GrinVar) : ∃ answer,
    «$fEqGrinExpr$c==» e (.GrinConstant (haskell (xs.map .GrinVarValue))) = some (boolean answer) ∧
      (answer = true → ∃ us, e = .GrinConstant us ∧ Binders (items us) xs) := by
  rw [«$fEqGrinExpr$c==».eq_def]
  cases e <;> try exact ⟨false, rfl, by simp⟩
  case GrinConstant us =>
    obtain ⟨answer, eq, reason⟩ := binders_eq (us := us) (xs := xs)
    exact ⟨answer, eq, fun h => ⟨us, rfl, reason h⟩⟩

theorem Binders.single (h : Binders [v] xs) : ∃ y x, key y = key x ∧ v = .GrinVarValue y ∧ xs = [x] := by
  cases h with
  | cons same rest => cases rest; exact ⟨_, _, same, rfl, rfl⟩

theorem Binders.values (h : Binders us xs) : ∀ ρ, values P ρ us = Grin.values P ρ (xs.map .GrinVarValue) := by
  intro ρ
  induction h with
  | nil => rfl
  | cons same _ ih => simp [Grin.values, value, same, ih]

theorem Binders.scope (h : Binders us xs) (has : Occurs us k) : ∃ x ∈ xs, key x = k := by
  induction h with
  | nil => exact absurd has occurs_nil
  | cons same _ ih =>
    rcases occurs_cons.mp has with has | has
    · exact ⟨_, .head _, same.symm.trans (occurs_var.mp has).symm⟩
    · exact let ⟨x, member, eq⟩ := ih has; ⟨x, .tail _ member, eq⟩

/-! ## The rule -/

/-- `bindSimplified` keeps the behavior of the bind. -/
theorem bindSimplified_correct {xs : GHC.Types.«[]» GrinVar} (set : Setting P P' Inv) (scope : EnvIn env S) (fresh : Fresh S (items xs))
    (small : Space (S.add (items xs))) (added : Added env (items xs) e₁ env')
    (good₁ : Good E S e e₁ fv₁) (good₂ : Good E (S.add (items xs)) body body₁ fv₂)
    (keeps₁ : Keeps P P' Inv env e e₁ fv₁) (keeps₂ : Keeps P P' Inv env' body body₁ fv₂) :
    ∃ e' fv, bindSimplified xs (.«(,)» e₁ fv₁) (.«(,)» body₁ fv₂) = some (.«(,)» e' fv) ∧ Good E S (.GrinBind xs e body) e' fv ∧
      Keeps P P' Inv env (.GrinBind xs e body) e' fv := by
  have operands : OperandsIn S e₁ := good₁.operandsIn good₁.free.inside
  have shrink : ∀ k, In fv₂ k → (∀ y ∈ items xs, key y ≠ k) → k ∈ S := by
    intro k has other
    rcases List.mem_append.mp (good₂.free.inside k has) with bound | member
    · obtain ⟨y, member, same⟩ := List.mem_map.mp bound
      exact absurd same (other y member)
    · exact member
  -- The claims after the first expression.
  have claims₂ : ∀ {L ρ H ws H₁}, LevelOK L → EnvOK P env ρ H → exec P L ρ e H = .ok ws H₁ →
      (items xs).length = ws.length → EnvOK P env' (ρ.bind (items xs) ws) H₁ :=
    fun ok claims result length => bindResults_ok (claims.later (exec_later set.keeps ok e result)) scope fresh
      operands (keeps₁.learns ok claims result) length added
  -- The two parts of an evaluation.
  have parts : ∀ {L ρ H ws H₂}, exec P L ρ (.GrinBind xs e body) H = .ok ws H₂ → ∃ ws₁ H₁,
      exec P L ρ e H = .ok ws₁ H₁ ∧ (items xs).length = ws₁.length ∧ exec P L (ρ.bind (items xs) ws₁) body H₁ = .ok ws H₂ := by
    intro L ρ H ws H₂ result
    rw [exec] at result
    obtain ⟨ws₁, H₁, first, second⟩ := andThen_ok result
    split at second
    · next length => exact ⟨ws₁, H₁, first, length, second⟩
    · simp at second
  have quiet₂ : ∀ {L ρ H}, LevelOK L → EnvOK P env ρ H → isPureExpression e₁ = .True → isPureExpression body₁ = .True →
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
  -- The first test of the generated code.
  have test : ∃ unused, (match isPureExpression e₁ with
      | .False => some GHC.Types.Bool.False
      | .True => (((GHC.Internal.Data.Foldable.any GHC.Types.«[]» GrinVar GHC.Internal.Foldable.«$fFoldable[]»
          (fun x => Data.Set.Internal.«member.go» GrinVar «$fOrdGrinVar» x fv₂)).bind fun f => f xs).bind fun v =>
            some (GHC.Classes.not v))) = some (boolean unused) ∧
      (unused = true → isPureExpression e₁ = .True ∧ ∀ k, In fv₂ k → ∀ y ∈ items xs, key y ≠ k) := by
    cases pure : isPureExpression e₁ with
    | False => exact ⟨false, rfl, by simp⟩
    | True =>
      have each : ∀ x ∈ items xs, Data.Set.Internal.«member.go» GrinVar «$fOrdGrinVar» x fv₂ =
          some (boolean (fv₂.Has varOrder x)) := fun x _ => good₂.free.good.member grinVar_orders
      refine ⟨_, bind_eq (any_eq each) (congrArg some (boolean_not _)), fun unused => ⟨rfl, fun k has y member same => ?_⟩⟩
      simp only [Bool.not_eq_eq_eq_not, Bool.not_true, List.any_eq_false] at unused
      exact unused y member (in_key.mp (same ▸ has))
  obtain ⟨unused, test, reason⟩ := test
  unfold bindSimplified
  cases unused with
  | true =>
    -- The body does not use the value, and the value has no effect.
    obtain ⟨pure, other⟩ := reason rfl
    have outside : ∀ k, In fv₂ k → k ∈ S := fun k has => shrink k has (other k has)
    refine ⟨_, _, bind_eq test rfl, ⟨⟨good₂.free.good, outside⟩, good₂.operands, good₂.fields, good₂.exact, good₂.call,
      let ⟨answer, eq, reason⟩ := good₂.noCase; ⟨answer, eq, fun h => by simp [hasCase, reason h]⟩⟩, ?_, ?_, ?_⟩
    · intro L L' R ρ ρ' H H' levels ok claims conf envs
      rw [exec]
      rcases keeps₁.quiet ok claims pure with bad | ⟨ws, extra, result⟩
      · rw [bad]; trivial
      · simp only [result, Res.andThen]
        split
        · next length =>
          refine keeps₂.related levels ok (claims₂ ok claims result length)
            (conf.sub (.refl _) (conf.heap.append extra) (set.inv conf.inv (.append _ _))) ?_
          intro k has w found
          rw [Rho.bind_other (other k has)] at found
          exact envs k has w found
        · trivial
    · intro L ρ H ws H₂ ok claims result
      obtain ⟨ws₁, H₁, first, length, second⟩ := parts result
      have learned := keeps₂.learns ok (claims₂ ok claims first length) second
      have inScope := good₂.operandsIn outside
      -- The binders are not in the operands of the body.
      cases body₁ <;> try trivial
      case GrinConstant vs =>
        obtain ⟨ws₀, found, same⟩ := learned
        rw [values_fresh fresh inScope] at found
        refine ⟨ws₀, found, same.imp id ?_⟩
        rintro ⟨v, w, w₀, single, one, one', twin, familiar⟩
        refine ⟨v, w, w₀, single, one, one', twin, familiar.outside added pure ?_⟩
        rintro x member y rfl same
        have name : key y ∈ S := inScope (.GrinVarValue y) (by rw [single]; exact .head _)
        exact fresh.2 x member (same ▸ name)
      case GrinStore n =>
        obtain ⟨a, vs, one, fields, node⟩ := learned
        exact ⟨a, vs, one, (values_fresh fresh inScope.1).symm.trans fields, node⟩
      case GrinFetch =>
        obtain ⟨a, pointer, node⟩ := learned
        exact ⟨a, (value_fresh fresh inScope).symm.trans pointer, node⟩
    · exact fun ok claims pure₂ => quiet₂ ok claims pure pure₂
  | false =>
    clear reason
    obtain ⟨same, equal, reason⟩ := constant_eq body₁ (items xs)
    have equal := bind_eq (next := fun v => «$fEqGrinExpr$c==» body₁ v)
      (bind_eq (next := fun v => some («$WGrinConstant» v)) (map_eq (list := xs) (f := fun x => some («$WGrinVarValue» x)) fun _ _ => rfl) rfl) equal
    cases same with
    | true =>
      -- The body only gives the binders.
      obtain ⟨us, rfl, binders⟩ := reason rfl
      have onlyBinders : ∀ k, In fv₂ k → ∃ y ∈ items xs, key y = k := fun k has =>
        binders.scope (good₂.exact us rfl k has)
      refine ⟨_, _, bind_eq test (bind_eq equal rfl), ⟨good₁.free, good₁.operands, good₁.fields, good₁.exact, good₁.call,
        let ⟨answer, eq, reason⟩ := good₁.noCase; ⟨answer, eq, fun h => by simp [hasCase, reason h]⟩⟩, ?_, ?_, ?_⟩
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
            have second := keeps₂.related (ρ' := Rho.empty.bind (items xs) ws') levels ok (claims₂ ok claims source length)
              conf₁ (by
                intro k has w found
                refine Rho.bind_related results length (fun none => ?_) w found
                obtain ⟨y, member, same⟩ := onlyBinders k has
                exact absurd same (none y member))
            have target' : exec P' L' (Rho.empty.bind (items xs) ws') (.GrinConstant us) H₁' = .ok ws' H₁' := by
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
        rcases same with rfl | ⟨v, w, w₁, single, rfl, rfl, twin, familiar⟩
        · exact learned₁
        · -- The result is a twin of the value of the binder.
          obtain ⟨y, x, sameKey, rfl, one⟩ := (single ▸ binders).single
          rw [one] at added fresh
          rcases familiar.binder added sameKey.symm scope operands fresh with ⟨n, rfl⟩ | ⟨v, rfl, familiar'⟩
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
    | false =>
      -- The bind stays.
      have small' : Space S := by
        unfold Space at small ⊢
        rw [Scope.length_add] at small
        omega
      obtain ⟨bound, rest, eq₁, eq₂, inside, has⟩ := good₂.free.without small
      obtain ⟨fv, eq₃, free, both⟩ := good₁.free.union inside small'
      refine ⟨.GrinBind xs e₁ body₁, _, bind_eq test (bind_eq equal (bind_eq (bind_eq (bind_eq eq₁ eq₂) eq₃) rfl)),
        ⟨free, fun k has => absurd has occurs_nil, by simp, by simp, by simp, ?_⟩, ?_, fun _ _ _ => trivial, ?_⟩
      · obtain ⟨answer, eq, reason⟩ := good₂.noCase
        refine ⟨answer, ?_, fun h => by simp [hasCase, reason h]⟩
        rw [«unboxedCase.isCaseValue».eq_def]
        exact eq
      · intro L L' R ρ ρ' H H' levels ok claims conf envs
        rw [exec, exec]
        refine .andThen (keeps₁.related levels ok claims conf
          (envs.sub (fun k has => (both k).mpr (.inl has)) (.refl _))) ?_
        intro ws ws' H₁ H₁' R₁ result _ more conf results
        rw [← results.length]
        split
        · next length =>
          refine keeps₂.related levels ok (claims₂ ok claims result length) conf (ERel.bind ?_ results length)
          exact envs.sub (fun k in₂ => (both k).mpr (.inr ((has k).mpr in₂))) more
        · trivial
      · simp [isPureExpression]

end Grin
