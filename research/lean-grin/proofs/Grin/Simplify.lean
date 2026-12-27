import Grin.SimplifyBind

/-!
# The generated simplifier is correct

`simplifyExpr_correct`: for code in the class of `inFragment`, the generated
`simplifyExpr` gives a result. The result and the source have related
evaluations.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P P' : Program} {Inv : Heap → Prop} {E : Env}

/-! ## The bind -/

/-- The general rule of the generated code for a bind. -/
theorem simplify_bind (inside : inFragment E S e = true) (notFailure : isMatchFailure e = .False)
    (distribute : ∀ x v binder alternatives, e = .GrinCase v binder alternatives →
      distributeCaseCall env x binder alternatives body = some .False)
    (first : simplifyExpr env e = some (.«(,)» e₁ fv₁)) (noCall : unboxedCall env xs e₁ body = some .Nothing)
    (noCase : unboxedCase env xs e₁ body = some .Nothing) (added : bindResults env xs e₁ = some env')
    (second : simplifyExpr env' body = some result) :
    simplifyExpr env (.GrinBind xs e body) = bindSimplified xs (.«(,)» e₁ fv₁) result := by
  rw [simplifyExpr.eq_def]
  dsimp only [share]
  rw [notFailure]
  dsimp only
  have value : ((simplifyExpr env e).bind fun result =>
      match result with
      | .«(,)» value _ => some value) = some e₁ := bind_eq first rfl
  have pair : ((simplifyExpr env e).bind fun result =>
      match result with
      | .«(,)» _ free => some (GHC.Tuple.Tuple2.«(,)» e₁ free)) = some (.«(,)» e₁ fv₁) := bind_eq first rfl
  have third : ((((simplifyExpr env e).bind fun result =>
      match result with
      | .«(,)» value _ => some value).bind fun value => bindResults env xs value).bind fun env => simplifyExpr env body) =
      some result := bind_eq (bind_eq value added) second
  cases e <;> try simp only [inFragment, Bool.false_eq_true] at inside
  case GrinCase v binder alternatives =>
    cases xs with
    | «[]» => exact bind_eq (bind_eq value noCall) (bind_eq (bind_eq value noCase)
        (bind_eq (bind_eq value pair) (bind_eq third rfl)))
    | «:» x rest =>
      cases rest with
      | «[]» => exact bind_eq (distribute x _ _ _ rfl) (bind_eq (bind_eq value noCall) (bind_eq (bind_eq value noCase)
          (bind_eq (bind_eq value pair) (bind_eq third rfl))))
      | «:» => exact bind_eq (bind_eq value noCall) (bind_eq (bind_eq value noCase)
          (bind_eq (bind_eq value pair) (bind_eq third rfl)))
  all_goals
    cases xs with
    | «[]» => exact bind_eq (bind_eq value noCall) (bind_eq (bind_eq value noCase) (bind_eq (bind_eq value pair) (bind_eq third rfl)))
    | «:» x rest =>
      cases rest <;>
        exact bind_eq (bind_eq value noCall) (bind_eq (bind_eq value noCase) (bind_eq (bind_eq value pair) (bind_eq third rfl)))

/-! ## The case -/

theorem map_pairs {alternatives : GHC.Types.«[]» GrinAlt} (h : ∀ x ∈ items alternatives, ∃ y,
    simplifyAlternative env v binder x = some y ∧ Q x y) :
    ∃ results, «simplifyExpr.map» env v binder alternatives = some results ∧ Pairs Q (items alternatives) (items results) := by
  induction alternatives with
  | «[]» => exact ⟨.«[]», by rw [«simplifyExpr.map».eq_def], trivial⟩
  | «:» x xs ih =>
    obtain ⟨y, first, one⟩ := h x (.head _)
    obtain ⟨ys, rest, all⟩ := ih fun z member => h z (.tail _ member)
    exact ⟨.«:» y ys, by rw [«simplifyExpr.map».eq_def]; exact bind_eq first (bind_eq rest rfl), one, all⟩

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
    (plain : isData (grinAltCon alternative) = false → grinAltBinders alternative = .«[]») :
    (items (grinAltBinders alternative)).length = fields.length := by
  obtain ⟨con, xs, rhs⟩ := alternative
  simp only [grinAltCon, grinAltBinders] at plain ⊢
  cases con with
  | GrinDefaultAlt =>
    obtain rfl := plain rfl
    simp only [matchAlt, grinAltCon, grinAltBinders, items, Option.some.injEq] at h
    simp [items, ← h]
  | GrinLitAlt l =>
    obtain rfl := plain rfl
    cases i with
    | lit l' => simp only [matchAlt, grinAltCon] at h; split at h <;> simp_all [items]
    | node => simp [matchAlt, grinAltCon] at h
  | GrinDataAlt name arity =>
    unfold matchAlt at h
    simp only [grinAltCon, grinAltBinders] at h
    cases i with
    | lit => cases h
    | node tag ws =>
      cases tag with
      | con actual missing =>
        have h : (if nameOf name = actual ∧ missing = 0 ∧ ws.length = (items xs).length then some ws else none) = some fields := h
        simp only [Option.ite_none_right_eq_some, Option.some.injEq] at h
        obtain ⟨⟨_, _, length⟩, rfl⟩ := h
        exact length.symm
      | _ => cases h

/-- A simplified alternative. -/
structure AltKeeps (P P' : Program) (Inv : Heap → Prop) (E env : Env) (S : Scope) (v : GrinValue) (binder : GrinVar)
    (alternative : GrinAlt) (result : GHC.Tuple.Tuple2 GrinAlt Vars) : Prop where
  con : grinAltCon (pairValue result).1 = grinAltCon alternative
  binders : grinAltBinders (pairValue result).1 = grinAltBinders alternative
  free : SetIn S (pairValue result).2
  noCase : ∃ answer, «unboxedCase.isCaseValue» (grinAltRhs (pairValue result).1) = some (boolean answer)
  rhs : ∃ env' fv, AltAdded env v binder alternative env' ∧
    (∀ k, In (pairValue result).2 k ↔ In fv k ∧ ∀ x ∈ binder :: items (grinAltBinders alternative), key x ≠ k) ∧
    Keeps P P' Inv env' (grinAltRhs alternative) (grinAltRhs (pairValue result).1) fv

/-- The result of the general rule for a case. -/
def caseResult (v : GrinValue) (binder : GrinVar) (alternatives : GHC.Types.«[]» GrinAlt) : GrinExpr :=
  match alternatives with
  | .«:» (.GrinAlt .GrinDefaultAlt .«[]» rhs) .«[]» => copies [binder] [v] rhs
  | _ => .GrinCase v binder alternatives

/-- The general rule of the generated code for a case. -/
theorem simplify_case (notSelected : selectAlternative env v binder alternatives = some .Nothing)
    (all : «simplifyExpr.map» env v binder alternatives = some results)
    (free : GHC.Internal.Foldable.«$fFoldable[]$cfoldMap» Vars _ (Data.Set.Internal.«$fMonoidSeta» GrinVar «$fOrdGrinVar»)
      (fun result => some (pairValue result).2) results = some free₁)
    (union : Data.Set.Internal.union GrinVar «$fOrdGrinVar» (freeValueVars v) free₁ = some fv) :
    simplifyExpr env (.GrinCase v binder alternatives) =
      some (.«(,)» (caseResult v binder (haskell ((items results).map fun result => (pairValue result).1))) fv) := by
  rw [simplifyExpr.eq_def]
  refine bind_eq notSelected (bind_eq all (bind_eq (map_eq (g := fun result => (pairValue result).1) (list := results) fun result _ => rfl) ?_))
  refine bind_eq ?_ (bind_eq (bind_eq free union) rfl)
  show _ = some (caseResult v binder (haskell ((items results).map fun result => (pairValue result).1)))
  generalize haskell ((items results).map fun result => (pairValue result).1) = alternatives
  unfold caseResult
  repeat' split
  all_goals first
    | rfl
    | (simp_all; done)
    | (next same => cases same; exact copies_eq rfl)

/-- The general rule: the simplifier changes each alternative. -/
theorem alternatives_correct (set : Setting P P' Inv) (scope : EnvIn env S) (small : Space S)
    (inside : inFragment E S (.GrinCase v binder alternatives) = true)
    (notSelected : selectAlternative env v binder alternatives = some .Nothing)
    (each : ∀ alternative ∈ items alternatives, ∃ result, simplifyAlternative env v binder alternative = some result ∧
      AltKeeps P P' Inv E env S v binder alternative result) :
    Correct P P' Inv E env S (.GrinCase v binder alternatives) := by
  simp only [inFragment, Bool.and_eq_true, decide_eq_true_eq, altsInFragment_iff] at inside
  obtain ⟨⟨scrutinee, fresh⟩, plain, last⟩ := inside
  obtain ⟨results, all, pairs⟩ := map_pairs each
  obtain ⟨free₁, eq₁, inScope₁, has₁⟩ := foldMap_sets (S := S) (list := results)
    (f := fun result => some (pairValue result).2) (Q := fun result k => In (pairValue result).2 k)
    (fun result member => ⟨_, rfl, (let ⟨_, _, keeps⟩ := pairs.right member; keeps.free), fun _ => .rfl⟩) small
  obtain ⟨inScope₂, has₂⟩ := freeValue scrutinee
  obtain ⟨fv, eq₂, inScope, has⟩ := inScope₂.union inScope₁ small
  have scrutinee_free : ∀ k, Occurs [v] k → In fv k := fun k occurs => (has k).mpr (.inl ((has₂ k).mpr occurs))
  have equation := simplify_case notSelected all eq₁ eq₂
  generalize new : haskell ((items results).map fun result => (pairValue result).1) = alternatives' at equation
  have new : items alternatives' = (items results).map fun result => (pairValue result).1 := by rw [← new, items_haskell]
  -- The result with a case.
  have related : ∀ {L L' R ρ ρ' H H'}, LevelRel P P' Inv L L' → LevelOK L → EnvOK P env ρ H → Conf P Inv R H H' →
      ERel R (In fv) ρ ρ' →
      Related P Inv R (exec P L ρ (.GrinCase v binder alternatives) H)
        (exec P' L' ρ' (.GrinCase v binder alternatives') H') := by
    intro L L' R ρ ρ' H H' levels ok claims conf envs
    rw [exec, exec]
    split
    · next w found =>
      obtain ⟨w', found', rel⟩ := value_related set conf envs scrutinee_free found
      simp only [found']
      split
      · next i seen =>
        obtain ⟨i', seen', inspected⟩ := inspect_related conf.heap rel seen
        simp only [seen']
        refine execAlts_related rel inspected (new ▸ pairs.map fun alternative result member member' keeps => ?_)
        obtain ⟨con, binders, _, _, env', fv', added, free, keeps⟩ := keeps
        refine ⟨con, binders, fun fields fields' matched fieldsRel => ?_⟩
        have altIn := plain alternative member
        have length : (items (grinAltBinders alternative)).length = fields.length := matchAlt_length matched altIn.plain
        refine keeps.related levels ok (altAdded_ok claims scope scrutinee fresh altIn found seen matched added)
          conf ?_
        have bound : ERel R (In fv') (ρ.bind (binder :: items (grinAltBinders alternative)) (w :: fields))
            (ρ'.bind (binder :: items (grinAltBinders alternative)) (w' :: fields')) := by
          refine ERel.bind (envs.sub (fun k in' => ?_) (.refl _)) ⟨rel, fieldsRel⟩ (by simp [length])
          exact (has k).mpr (.inr ((has₁ k).mpr ⟨result, member', (free k).mpr in'⟩))
        exact bound
      · trivial
    · trivial
  have quiet : isPureExpression (caseResult v binder alternatives') = .False := by
    unfold caseResult; split <;> rfl
  have parts : ∀ k, ¬Occurs (operands (caseResult v binder alternatives')) k := by
    unfold caseResult; split <;> exact fun _ => occurs_nil
  have shape : (∃ e, caseResult v binder alternatives' = .GrinBind (.«:» binder .«[]») (.GrinConstant (.«:» v .«[]»)) e) ∨
      caseResult v binder alternatives' = .GrinCase v binder alternatives' := by
    unfold caseResult; split
    · exact .inl ⟨_, rfl⟩
    · exact .inr rfl
  refine ⟨_, _, equation, ⟨inScope, fun k occurs => absurd occurs (parts k), ?_, ?_, ?_, ?_⟩, ?_, ?_, ?_⟩
  · rcases shape with ⟨e, eq⟩ | eq <;> rw [eq] <;> simp
  · rcases shape with ⟨e, eq⟩ | eq <;> rw [eq] <;> simp
  · rcases shape with ⟨e, eq⟩ | eq <;> rw [eq] <;> simp
  · have ends : ∃ answer, «unboxedCase.isCaseValue» (caseResult v binder alternatives') = some (boolean answer) := by
      unfold caseResult
      split
      · next rhs =>
        cases results with
        | «[]» => cases new
        | «:» result rest =>
          simp only [items, List.map_cons, List.cons.injEq] at new
          obtain ⟨_, _, keeps⟩ := pairs.right (.head _)
          obtain ⟨answer, eq⟩ := keeps.noCase
          rw [← new.1] at eq
          refine ⟨answer, ?_⟩
          rw [«unboxedCase.isCaseValue».eq_def]
          exact eq
      · exact ⟨true, by rw [«unboxedCase.isCaseValue».eq_def]; rfl⟩
    exact let ⟨answer, eq⟩ := ends; ⟨answer, eq, fun _ => rfl⟩
  · intro L L' R ρ ρ' H H' levels ok claims conf envs
    have general := related levels ok claims conf envs
    unfold caseResult
    split
    · next rhs =>
      -- The simplified case has only a default alternative.
      cases found : value P ρ v with
      | none => simp only [exec, found]; trivial
      | some w =>
        cases seen : inspect H w with
        | none => simp only [exec, found, seen]; trivial
        | some i =>
          obtain ⟨w', found', rel⟩ := value_related set conf envs scrutinee_free found
          obtain ⟨i', seen', _⟩ := inspect_related conf.heap rel seen
          rw [exec_default found' seen']
          exact general
    · exact general
  · intro L ρ H ws H₁ _ _ _
    rcases shape with ⟨e, eq⟩ | eq <;> rw [eq] <;> trivial
  · intro L ρ H _ _ pure; rw [quiet] at pure; cases pure

/-- A case without alternatives is a runtime error, so the simplifier removes
the body of the bind. -/
theorem failure_correct {xs : GHC.Types.«[]» GrinVar} (inside : inFragment E S e = true) (room : S.length + weight e < space)
    (failure : isMatchFailure e = .True)
    (distribute : ∀ x v binder alternatives, e = .GrinCase v binder alternatives →
      distributeCaseCall env x binder alternatives body = some .False) :
    Correct P P' Inv E env S (.GrinBind xs e body) := by
  unfold isMatchFailure at failure
  split at failure
  case h_2 => cases failure
  next v binder alternatives =>
  split at failure
  case h_2 => cases failure
  have bad : ∀ {L : Level} {ρ H}, exec P L ρ (.GrinBind xs (.GrinCase v binder .«[]») body) H = .err := by
    intro L ρ H
    rw [exec, exec]
    split
    · split <;> rfl
    · rfl
  obtain ⟨fv, eq, free⟩ := free_exists inside room
  refine ⟨.GrinCase v binder .«[]», fv, ?_, ⟨free, fun k occurs => absurd occurs occurs_nil, by simp, by simp, by simp,
    true, by rw [«unboxedCase.isCaseValue».eq_def]; rfl, fun _ => rfl⟩, ?_, ?_, ?_⟩
  · rw [simplifyExpr.eq_def]
    cases xs with
    | «[]» => exact bind_eq eq rfl
    | «:» x rest =>
      cases rest with
      | «[]» => exact bind_eq (distribute x _ _ _ rfl) (bind_eq eq rfl)
      | «:» => exact bind_eq eq rfl
  · intros; rw [bad]; trivial
  · intro _ _ _ _ _ _ _ result; rw [bad] at result; cases result
  · intros; exact .inl bad

/-! ## The theorem -/

/-- The generated `simplifyExpr` gives a correct result for each expression in
the class. The size of the expression and of the scope has a limit, because a
set with more than `2^60` elements can have an incorrect size field. -/
theorem simplifyExpr_correct (set : Setting P P' Inv) (tables : Tables E) : ∀ {e S env}, inFragment E S e = true → SameBase E env →
    EnvIn env S → S.length + weight e < space → (envPointers env).count + weight e < space → Correct P P' Inv E env S e := by
  intro e
  induction h : weight e using Nat.strongRecOn generalizing e with
  | _ size ih =>
    intro S env inside base scope room pointers
    have small := space_scope room
    have whole := inside
    unfold inFragment at inside
    split at inside <;> simp only [Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq, reduceCtorEq,
      Bool.not_eq_eq_eq_not, Bool.not_true] at inside
    · exact constant_correct set inside small
    · exact prim_correct set inside small
    · exact store_correct set inside (space_limit (by simp only [weight] at h; omega)) scope small
    · exact eval_correct set inside scope small
    · exact fetch_correct set inside scope small
    · exact call_correct set base tables inside.1 inside.2 small
    · next xs e body =>
      obtain ⟨⟨⟨first, fresh⟩, second⟩, other⟩ := inside
      simp only [weight] at h
      have length := Scope.length_add (S := S) (xs := items xs)
      have small' : Space (S.add (items xs)) := space_scope (n := weight body) (by omega)
      obtain ⟨e₁, fv₁, simplified₁, good₁, keeps₁⟩ := ih _ (by omega) rfl first base scope (by omega) (by omega)
      obtain ⟨env', result₁, added, scope', count⟩ := bindResults_added (e := e₁) (xs := xs) scope
        (good₁.operandsIn good₁.free.inside) (space_limit (by omega)) small' (space_limit (by omega))
      obtain ⟨body₁, fv₂, simplified₂, good₂, keeps₂⟩ := ih _ (by omega) rfl second
        (base.trans added.base) scope' (by omega) (by omega)
      obtain ⟨e', fv, result, good, keeps⟩ := bindSimplified_correct set scope fresh small' added good₁ good₂ keeps₁ keeps₂
      have distribute : ∀ x v binder alternatives, e = .GrinCase v binder alternatives →
          distributeCaseCall env x binder alternatives body = some .False := by
        rintro x v binder alternatives rfl
        exact distributeCaseCall_false (v := v) scope second (by omega)
      cases failure : isMatchFailure e with
      | True => exact failure_correct first (by omega) failure distribute
      | False =>
        exact ⟨e', fv, (simplify_bind first failure distribute simplified₁ (unboxedCall_none tables base good₁)
          (unboxedCase_none tables base good₁ second (by omega) other) result₁ simplified₂).trans result, good, keeps⟩
    · next v binder alternatives =>
      obtain ⟨selected, result, correct⟩ := selectAlternative_correct whole scope (space_limit (by omega))
      cases selected with
      | some e =>
        -- The scrutinee is known.
        obtain ⟨inside', less, same⟩ := correct e rfl
        obtain ⟨e', fv, simplified, good, keeps⟩ := ih _ (h ▸ less) rfl inside' base scope (by omega) (by omega)
        refine ⟨e', fv, ?_, ⟨good.free, good.operands, good.fields, good.exact, good.call,
          let ⟨answer, eq, _⟩ := good.noCase; ⟨answer, eq, fun _ => rfl⟩⟩, ?_, ?_, ?_⟩
        · rw [simplifyExpr.eq_def]
          exact bind_eq result simplified
        · exact fun levels ok claims conf envs => same claims ▸ keeps.related levels ok claims conf envs
        · exact fun ok claims result => keeps.learns ok claims (same claims ▸ result)
        · exact fun ok claims pure => same claims ▸ keeps.quiet ok claims pure
      | none =>
        refine alternatives_correct set scope small whole result fun alternative member => ?_
        rw [altsInFragment_iff] at inside
        have less := altWeight_le member
        simp only [weight] at h
        have length : ((S.add [binder]).add (items (grinAltBinders alternative))).length =
            (items (grinAltBinders alternative)).length + (1 + S.length) := by simp only [Scope.length_add, List.length_singleton]
        obtain ⟨env', added, scope', count, equation⟩ := simplifyAlternative_added (alternative := alternative) (binder := binder) scope inside.1.1
          (space_scope (n := 0) (by omega)) (space_limit (by omega)) (space_limit (by omega))
        obtain ⟨rhs, fv, simplified, good, keeps⟩ := ih _ (by omega) rfl (inside.2.1 alternative member).rhs
          (base.trans added.base) scope' (by omega) (by omega)
        obtain ⟨fv', result', free, has⟩ := equation rhs fv simplified good.free
        exact ⟨.«(,)» (.GrinAlt (grinAltCon alternative) (grinAltBinders alternative) rhs) fv', result', rfl, rfl, free, let ⟨answer, eq, _⟩ := good.noCase; ⟨answer, eq⟩, env', fv, added, has, keeps⟩

end Grin
