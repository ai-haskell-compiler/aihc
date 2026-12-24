import Grin.Fragment
import Grin.Equality

/-!
# The rules for `case`

A case of a known node, or of a literal, becomes the selected alternative.
The other alternatives get claims about the scrutinee.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

variable {P : Program} {L : Level} {E : Env}

theorem exec_case (found : value P ρ v = some w) (seen : inspect H w = some i)
    (selected : select w i alternatives = some (alternative, fields)) :
    exec P L ρ (.GrinCase v binder alternatives) H =
      exec P L ((ρ.set binder w).bind alternative.grinAltBinders fields) alternative.grinAltRhs H := by
  rw [exec]
  simp only [found, seen, execAlts_select, selected]

/-- The rule for a known scrutinee: the selected expression is in the class,
it is smaller, and it has the evaluation of the case. -/
theorem selectAlternative_correct (inside : inFragment E S (.GrinCase v binder alternatives) = true)
    (scope : EnvIn env S) (selected : selectAlternative env v binder alternatives = some e) :
    inFragment E S e = true ∧ weight e < weight (.GrinCase v binder alternatives) ∧
      ∀ {ρ H}, EnvOK P env ρ H →
        exec P L ρ (.GrinCase v binder alternatives) H = exec P L ρ e H := by
  simp only [inFragment, Bool.and_eq_true, decide_eq_true_eq, altsInFragment_iff] at inside
  obtain ⟨⟨scrutinee, fresh⟩, plain, last⟩ := inside
  -- All cases have this form.
  have finish : ∀ {alternative : GrinAlt} {fields : List GrinValue}, alternative ∈ alternatives →
      alternative.grinAltBinders.length = fields.length → (∀ u ∈ fields, ValueIn S u) →
      (∀ {ρ H}, EnvOK P env ρ H → ∃ w i ws, value P ρ v = some w ∧ inspect H w = some i ∧
        values P ρ fields = some ws ∧ select w i alternatives = some (alternative, ws)) →
      e = bindCopies ((binder, v) :: GHC.Internal.List.zip alternative.grinAltBinders fields) alternative.grinAltRhs →
      inFragment E S e = true ∧ weight e < weight (.GrinCase v binder alternatives) ∧
        ∀ {ρ H}, EnvOK P env ρ H → exec P L ρ (.GrinCase v binder alternatives) H = exec P L ρ e H := by
    rintro alternative fields member length fieldsIn semantic rfl
    obtain ⟨_, fresh', rhs⟩ := plain alternative member
    have chain : bindCopies ((binder, v) :: GHC.Internal.List.zip alternative.grinAltBinders fields) alternative.grinAltRhs =
        bindCopies (GHC.Internal.List.zip (binder :: alternative.grinAltBinders) (v :: fields)) alternative.grinAltRhs := rfl
    have all : Fresh S (binder :: alternative.grinAltBinders) := by
      have := fresh.2 binder (.head _)
      simp only [Fresh, Scope.add, List.map_cons, List.map_nil, List.mem_append, not_or,
        List.nodup_cons, List.mem_map, List.mem_cons, forall_eq_or_imp] at fresh' ⊢
      refine ⟨⟨?_, fresh'.1⟩, this, fun x member => (fresh'.2 x member).2⟩
      rintro ⟨x, member, same⟩
      exact (fresh'.2 x member).1.1 same
    have operands : ∀ u ∈ v :: fields, ValueIn S u := by
      simp only [List.mem_cons, forall_eq_or_imp]; exact ⟨scrutinee, fieldsIn⟩
    refine ⟨?_, ?_, fun ok => ?_⟩
    · rw [chain]
      refine inFragment_copies (by simp [length]) all operands (inFragment_congr (fun k => ?_) rhs)
      simp [Scope.add, or_left_comm]
    · have := altWeight_le member
      rw [weight_bindCopies, weight]
      simp only [List.length_cons, Hs.zip_eq, List.length_zip]
      omega
    · obtain ⟨w, i, ws, found, seen, values', choice⟩ := semantic ok
      rw [chain, exec_copies (ws := w :: ws) (by simp [length]) all operands (by simp [values, found, values']),
        exec_case found seen choice]
      rfl
  unfold selectAlternative at selected
  simp only [] at selected
  split at selected
  · -- A known constructor.
    next name fields known =>
    simp only [Option.bind_eq_bind, Option.bind_eq_some_iff, Option.some.injEq] at selected
    obtain ⟨alternative, found, binds, copies, rfl⟩ := selected
    have member := find_mem found
    have fieldsIn := knownNode_in scope known
    have semantic : ∀ {ρ H}, EnvOK P env ρ H → ∃ a ws, value P ρ v = some (.loc a) ∧
        values P ρ fields = some ws ∧ inspect H (.loc a) = some (.node (.GrinConstructor name 0) ws) := by
      intro ρ H ok
      obtain ⟨a, ws, pointer, values', c, cell, stored⟩ := knownNode_points ok known
      obtain rfl := stored
      exact ⟨a, ws, pointer, values', by simp [inspect, cell]⟩
    split at copies
    · next _ _ con =>
      split at copies
      · next length =>
        split at copies
        · cases copies
          have length : alternative.grinAltBinders.length = fields.length := by
            have := eq_of_beq length
            simp only [Hs.length_eq] at this
            omega
          refine finish member length fieldsIn (fun {ρ H} ok => ?_) rfl
          obtain ⟨a, ws, pointer, values', seen⟩ := semantic ok
          refine ⟨_, _, ws, pointer, seen, values', ?_⟩
          rcases select_data (tag := .GrinConstructor name 0) (w := .loc a) (ws := ws) rfl last plain found with
            ⟨_, _, choice⟩ | ⟨other, _⟩
          · exact choice (length.trans (values_length values'))
          · simp [con] at other
        · simp at copies
      · simp at copies
    · next other =>
      split at copies
      · simp at copies
      · cases copies
        have noBinders : alternative.grinAltBinders = [] := (plain alternative member).plain fun name arity con =>
          other name arity con
        refine finish (fields := []) member (by simp [noBinders]) (by simp) (fun {ρ H} ok => ?_) (by simp [noBinders, Hs.zip_eq])
        obtain ⟨a, ws, pointer, values', seen⟩ := semantic ok
        refine ⟨_, _, [], pointer, seen, rfl, ?_⟩
        rcases select_data (tag := .GrinConstructor name 0) (w := .loc a) (ws := ws) rfl last plain found with
          ⟨arity, con, _⟩ | ⟨_, _, choice⟩
        · exact absurd con (other _ _)
        · exact choice
  · split at selected
    · -- A literal.
      next l _ =>
      simp only [Option.bind_eq_bind, Option.bind_eq_some_iff, Option.some.injEq] at selected
      obtain ⟨alternative, found, rfl⟩ := selected
      obtain ⟨noBinders, choice⟩ := select_literal (w := .lit l) last plain found
      exact finish (fields := []) (find_mem found) (by simp [noBinders]) (by simp)
        (fun _ => ⟨.lit l, .lit l, [], rfl, rfl, rfl, choice⟩) (by simp [noBinders, Hs.zip_eq])
    · simp at selected

/-! ## The claims in an alternative -/

/-- The variables that have the scrutinee as their value. -/
def matchedVars (v : GrinValue) (binder : GrinVar) : List GrinVar :=
  binder :: match v with
    | .GrinVarValue x => [x]
    | _ => []

/-- The claims that an alternative adds. -/
inductive AltAdded (env : Env) (v : GrinValue) (binder : GrinVar) (alternative : GrinAlt) : Env → Prop
  | nothing : AltAdded env v binder alternative env
  | node : alternative.grinAltCon = .GrinDataAlt name arity →
      AltAdded env v binder alternative
        ((matchedVars v binder).foldl
          (fun current x => know x (pointerNode (name, alternative.grinAltBinders)) current)
          (forget (matchedVars v binder) env))
  | evaluated : AltAdded env v binder alternative
      ((matchedVars v binder).foldl (fun current x => evaluated x current) (forget (matchedVars v binder) env))

theorem simplifyAlternative_added : ∃ env', AltAdded env v binder alternative env' ∧
    ∀ rhs fv, simplifyExpr env' alternative.grinAltRhs = some (rhs, fv) →
      simplifyAlternative env v binder alternative = some ({ alternative with grinAltRhs := rhs },
        Hs.Set.difference fv (Hs.Set.fromList (binder :: alternative.grinAltBinders))) := by
  rw [simplifyAlternative.eq_def]
  simp only []
  split
  · exact ⟨_, .nothing, fun rhs fv h => by simp [h]⟩
  · split
    · next con =>
      refine ⟨_, .node con, fun rhs fv h => ?_⟩
      cases v <;> simp only [matchedVars, pointerNode] at h <;> simp only [Hs.foldl'_eq, Hs.map_eq, h] <;> rfl
    · refine ⟨_, .evaluated, fun rhs fv h => ?_⟩
      cases v <;> simp only [matchedVars] at h <;>
        simp only [Hs.foldl'_eq, show GHC.Internal.Base.flip evaluated = fun current x => evaluated x current from rfl, h] <;> rfl

theorem matched_in (scrutinee : ValueIn S v) (member : x ∈ matchedVars v binder) : key x ∈ S.add [binder] := by
  simp only [matchedVars, List.mem_cons] at member
  rcases member with rfl | member
  · exact key_added (.head _)
  · cases v <;> simp at member
    subst member
    exact List.mem_append_right _ scrutinee

/-! Claims about each variable of a list. -/

theorem know_all_in {n : GrinNode} (fields : ∀ v ∈ n.grinNodeFields, ValueIn S v) : ∀ {xs : List GrinVar} {env : Env}, EnvIn env S →
    (∀ x ∈ xs, key x ∈ S) → EnvIn (xs.foldl (fun current x => know x n current) env) S
  | [], _, start, _ => start
  | x :: xs, env, start, names =>
    know_all_in (xs := xs) (env := know x n env) fields (know_in start (names x (.head _)) fields) fun y member => names y (.tail _ member)

theorem evaluated_all_in : ∀ {xs : List GrinVar} {env : Env}, EnvIn env S → (∀ x ∈ xs, key x ∈ S) →
    EnvIn (xs.foldl (fun current x => evaluated x current) env) S
  | [], _, start, _ => start
  | x :: xs, env, start, names =>
    evaluated_all_in (xs := xs) (env := evaluated x env) (evaluated_in start (names x (.head _))) fun y member => names y (.tail _ member)

theorem know_all_ok : ∀ {xs : List GrinVar} {env : Env}, EnvOK P env ρ H → (∀ x ∈ xs, Points P H ρ (.GrinVarValue x) n) →
    EnvOK P (xs.foldl (fun current x => know x n current) env) ρ H
  | [], _, start, _ => start
  | x :: xs, env, start, points =>
    know_all_ok (xs := xs) (env := know x n env) (know_ok start (points x (.head _))) fun y member => points y (.tail _ member)

theorem evaluated_all_ok (whnf : Whnf H w) : ∀ {xs : List GrinVar} {env : Env}, EnvOK P env ρ H → (∀ x ∈ xs, ρ (key x) = some w) →
    EnvOK P (xs.foldl (fun current x => evaluated x current) env) ρ H
  | [], _, start, _ => start
  | x :: xs, env, start, names =>
    evaluated_all_ok (xs := xs) (env := evaluated x env) whnf (evaluated_ok start (names x (.head _)) whnf) fun y member => names y (.tail _ member)

theorem altAdded_in (scope : EnvIn env S) (scrutinee : ValueIn S v) (added : AltAdded env v binder alternative env') :
    EnvIn env' ((S.add [binder]).add alternative.grinAltBinders) := by
  have start : EnvIn (forget (matchedVars v binder) env) ((S.add [binder]).add alternative.grinAltBinders) :=
    (forget_in scope).mono fun k inside => List.mem_append_right _ (List.mem_append_right _ inside)
  have names : ∀ x ∈ matchedVars v binder, key x ∈ (S.add [binder]).add alternative.grinAltBinders :=
    fun x member => List.mem_append_right _ (matched_in scrutinee member)
  cases added with
  | nothing => exact scope.mono fun k inside => List.mem_append_right _ (List.mem_append_right _ inside)
  | node =>
    refine know_all_in (fun u member => ?_) start names
    obtain ⟨y, bound, rfl⟩ := List.mem_map.mp member
    exact key_added bound
  | evaluated => exact evaluated_all_in start names

theorem inspect_whnf (seen : inspect H w = some i) : Whnf H w := by
  cases w with
  | lit => trivial
  | loc a =>
    simp only [inspect] at seen
    split at seen
    · next cell => exact ⟨_, _, cell⟩
    · simp at seen

theorem altAdded_ok (ok : EnvOK P env ρ H) (scope : EnvIn env S) (scrutinee : ValueIn S v)
    (fresh : Fresh S [binder]) (altIn : AltIn E (S.add [binder]) alternative) (found : value P ρ v = some w)
    (seen : inspect H w = some i) (matched : matchAlt w i alternative = some fields)
    (added : AltAdded env v binder alternative env') :
    EnvOK P env' ((ρ.set binder w).bind alternative.grinAltBinders fields) H := by
  have start : EnvOK P env ((ρ.set binder w).bind alternative.grinAltBinders fields) H :=
    (ok.bind (ws := [w]) scope fresh).bind (scope.mono fun _ => List.mem_append_right _) altIn.fresh
  have names : ∀ x ∈ matchedVars v binder,
      ((ρ.set binder w).bind alternative.grinAltBinders fields) (key x) = some w := by
    intro x member
    have inside := matched_in (S := S) scrutinee member
    rw [Rho.bind_other fun y bound same => altIn.fresh.2 y bound (same ▸ inside)]
    simp only [matchedVars, List.mem_cons] at member
    rcases member with rfl | member
    · simp [Rho.set]
    · cases v <;> simp at member
      subst member
      rw [show (ρ.set binder w) = ρ.bind [binder] [w] from rfl]
      rw [Rho.bind_other fun y bound same => fresh.2 y bound (same ▸ scrutinee)]
      exact found
  cases added with
  | nothing => exact start
  | evaluated => exact evaluated_all_ok (inspect_whnf seen) (forget_ok start) names
  | @node name arity con =>
    -- The scrutinee points at the node that the alternative names.
    have node : ∃ a, w = .loc a ∧ H[a]? = some (.node (.GrinConstructor name 0) fields) ∧
        alternative.grinAltBinders.length = fields.length := by
      obtain ⟨c, xs, rhs⟩ := alternative
      simp only at con
      subst con
      unfold matchAlt at matched
      simp only [] at matched
      split at matched <;> simp only [reduceCtorEq] at *
      next same =>
        split at matched
        · next equal =>
          cases same
          cases matched
          obtain ⟨rfl, length⟩ := equal
          cases w with
          | lit => simp [inspect] at seen
          | loc a =>
            simp only [inspect] at seen
            split at seen
            · next cell => cases seen; exact ⟨a, rfl, cell, length.symm⟩
            · simp at seen
        · simp at matched
    obtain ⟨a, rfl, cell, length⟩ := node
    exact know_all_ok (forget_ok start) fun x member =>
      ⟨a, fields, names x member, values_bound altIn.fresh.1 length, _, cell, rfl⟩

/-- A default alternative alone is a bind of the scrutinee. -/
theorem exec_default (found : value P ρ v = some w) (seen : inspect H w = some i) :
    exec P L ρ (bindCopies [(binder, v)] rhs) H = exec P L ρ (.GrinCase v binder [⟨.GrinDefaultAlt, [], rhs⟩]) H := by
  rw [exec_case (alternative := ⟨.GrinDefaultAlt, [], rhs⟩) (fields := []) found seen (by simp [select, matchAlt])]
  change exec P L ρ (.GrinBind [binder] (.GrinConstant [v]) rhs) H = _
  rw [exec, exec]
  simp [values, found, Res.andThen, Rho.bind]

end Grin
