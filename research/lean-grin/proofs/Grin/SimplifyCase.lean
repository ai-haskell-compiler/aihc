import Grin.FreeVariables

/-!
# The rules for `case`

A case of a known node, or of a literal, becomes the selected alternative.
The other alternatives get claims about the scrutinee.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P : Program} {L : Level} {E : Env}

theorem exec_case (found : value P ρ v = some w) (seen : inspect H w = some i)
    (selected : select w i (items alternatives) = some (alternative, fields)) :
    exec P L ρ (.GrinCase v binder alternatives) H =
      exec P L ((ρ.set binder w).bind (items (grinAltBinders alternative)) fields) (grinAltRhs alternative) H := by
  rw [exec]
  simp only [found, seen, execAlts_select, selected]

/-- `find` with a composition of a test and `grinAltCon`. -/
theorem find_alternative {alternatives : GHC.Types.«[]» GrinAlt} {test : GrinAltCon → Option GHC.Types.Bool} {q : GrinAlt → Bool}
    (h : ∀ a ∈ items alternatives, test (grinAltCon a) = some (boolean (q a))) :
    GHC.Internal.Base.«foldr.go» GrinAlt (GHC.Prim.Base.Maybe GrinAlt)
      (fun a0 => some fun a1 => (GHC.Internal.Base.«.» GrinAltCon GHC.Types.Bool GrinAlt test (fun a0 => some (grinAltCon a0)) a0).bind fun v =>
        match v with
        | .True => some (.Just a0)
        | .False => some a1)
      .Nothing alternatives = some (maybe ((items alternatives).find? q)) := by
  refine find_eq fun a member y => ?_
  have step : GHC.Internal.Base.«.» GrinAltCon GHC.Types.Bool GrinAlt test (fun a0 => some (grinAltCon a0)) a = some (boolean (q a)) := by
    simp only [GHC.Internal.Base.«.», Option.bind_some, h a member]
  simp only [step, Option.bind_some]
  cases q a <;> rfl

theorem maybe_or (x y : Option a) : GHC.Internal.Base.«$fAlternativeMaybe$c<|>» a (maybe x) (maybe y) = maybe (x.or y) := by
  cases x <;> cases y <;> rfl

/-- The rule for a known scrutinee has a result. The selected expression is in
the class, it is smaller, and it has the evaluation of the case. -/
theorem selectAlternative_correct (inside : inFragment E S (.GrinCase v binder alternatives) = true)
    (scope : EnvIn env S) (small : weight (.GrinCase v binder alternatives) < limit) :
    ∃ result, selectAlternative env v binder alternatives = some (maybe result) ∧ ∀ e, result = some e →
      inFragment E S e = true ∧ weight e < weight (.GrinCase v binder alternatives) ∧
      ∀ {P : Program} {L : Level} {ρ H}, EnvOK P env ρ H →
        exec P L ρ (.GrinCase v binder alternatives) H = exec P L ρ e H := by
  simp only [inFragment, Bool.and_eq_true, decide_eq_true_eq, altsInFragment_iff] at inside
  obtain ⟨⟨scrutinee, fresh⟩, plain, last⟩ := inside
  let Good (result : Option (GHC.Prim.Base.Maybe GrinExpr)) := ∃ answer, result = some (maybe answer) ∧ ∀ e, answer = some e →
      inFragment E S e = true ∧ weight e < weight (.GrinCase v binder alternatives) ∧
      ∀ {P : Program} {L : Level} {ρ H}, EnvOK P env ρ H →
        exec P L ρ (.GrinCase v binder alternatives) H = exec P L ρ e H
  change Good _
  have nothing : ∀ {result}, result = some .Nothing → Good result := fun h => ⟨none, h, by simp⟩
  -- All results have this form.
  have finish : ∀ {alternative : GrinAlt} {fields : List GrinValue} {result}, alternative ∈ items alternatives →
      (items (grinAltBinders alternative)).length = fields.length → (∀ u ∈ fields, ValueIn S u) →
      (∀ {P : Program} {ρ H}, EnvOK P env ρ H → ∃ w i ws, value P ρ v = some w ∧ inspect H w = some i ∧
        values P ρ fields = some ws ∧ select w i (items alternatives) = some (alternative, ws)) →
      result = some (.Just (copies (binder :: items (grinAltBinders alternative)) (v :: fields) (grinAltRhs alternative))) →
      Good result := by
    rintro alternative fields result member length fieldsIn semantic same
    refine ⟨some _, same, ?_⟩
    rintro _ ⟨⟩
    obtain ⟨_, _, fresh', rhs⟩ := plain alternative member
    have all : Fresh S (binder :: items (grinAltBinders alternative)) := by
      have := fresh.2 binder (.head _)
      simp only [Fresh, Scope.add, List.map_cons, List.map_nil, List.mem_append, not_or,
        List.nodup_cons, List.mem_map, List.mem_cons, forall_eq_or_imp] at fresh' ⊢
      refine ⟨⟨?_, fresh'.1⟩, this, fun x member => (fresh'.2 x member).2⟩
      rintro ⟨x, member, same⟩
      exact (fresh'.2 x member).1.1 same
    have operands : ∀ u ∈ v :: fields, ValueIn S u := by
      simp only [List.mem_cons, forall_eq_or_imp]; exact ⟨scrutinee, fieldsIn⟩
    refine ⟨?_, ?_, fun {P L ρ H} ok => ?_⟩
    · refine inFragment_copies (by simp [length]) all operands (inFragment_congr (fun k => ?_) rhs)
      simp [Scope.add, or_left_comm]
    · have := altWeight_le member
      refine Nat.lt_of_le_of_lt weight_copies ?_
      simp only [List.length_cons, weight]
      omega
    · obtain ⟨w, i, ws, found, seen, values', choice⟩ := semantic ok
      rw [exec_copies (ws := w :: ws) (by simp [length]) all operands (by simp [values, found, values']),
        exec_case found seen choice]
      rfl
  have chosen : ∀ {a : Type} {x : a} {result : Option a} {next : a → Option (GHC.Prim.Base.Maybe GrinExpr)}, result = some x →
      Good (next x) → Good (result.bind next) := by rintro a x result next rfl good; exact good
  generalize whole : selectAlternative env v binder alternatives = result
  unfold selectAlternative at whole
  extract_lets sameRep _ _ defaultAlternative _ _ _ x_fail at whole
  have default : defaultAlternative.force = some (maybe ((items alternatives).find? fun a => isDefault (grinAltCon a))) :=
    find_alternative (test := fun con => «$fEqGrinAltCon$c==» con .GrinDefaultAlt) fun a _ => isDefault_eq (grinAltCon a)
  -- The rule for a literal.
  have literal : Good (x_fail env) := by
    simp only [x_fail]
    clear whole x_fail
    split
    · next l _ _ =>
      have first := find_alternative (test := fun con => «$fEqGrinAltCon$c==» con («$WGrinLitAlt» l)) (q := literalTest l)
        fun a member => isLiteral_eq (plain a member).compares
      refine chosen (bind_eq first (bind_eq default rfl)) ?_
      rw [maybe_or]
      cases found : ((items alternatives).find? (literalTest l)).or ((items alternatives).find? fun a => isDefault (grinAltCon a)) with
      | none => exact nothing rfl
      | some alternative =>
        obtain ⟨noBinders, _⟩ := select_literal (w := .lit l) last plain found
        refine finish (fields := []) (find_mem found) (by simp [noBinders, items]) (by simp)
          (fun _ => ⟨.lit l, .lit l, [], rfl, rfl, rfl, (select_literal last plain found).2⟩) ?_
        exact bind_eq (copies_eq (xs := binder :: items (grinAltBinders alternative)) (vs := [.GrinLitValue l])
          (list := .«:» (.«(,)» binder (.GrinLitValue l)) .«[]») (by simp [items])) rfl
    · exact nothing rfl
  clear_value x_fail
  subst whole
  rw [knownNode_eq scope]
  cases known : knownAt env v with
  | none => exact literal
  | some n =>
    obtain ⟨fieldsIn, short⟩ := knownNode_in scope known
    obtain ⟨tag, fields⟩ := n
    cases tag <;> try exact literal
    next name missing =>
    simp only [Option.bind_some, maybe]
    rw [intEq_eq]
    cases zero : missing == 0 with
    | false => exact literal
    | true =>
      obtain rfl := eq_of_beq zero
      have first := find_alternative (alternatives := alternatives) (test := fun con => some (isDataAlt name con)) (q := dataTest name)
        fun a _ => congrArg some (isDataAlt_eq name a)
      have semantic : ∀ {P : Program} {ρ H}, EnvOK P env ρ H → ∃ a ws, value P ρ v = some (.loc a) ∧
          values P ρ (items fields) = some ws ∧ inspect H (.loc a) = some (.node (.con (nameOf name) 0) ws) := by
        intro P ρ H ok
        obtain ⟨a, ws, pointer, values', c, cell, stored⟩ := knownNode_points ok known
        obtain rfl := stored
        exact ⟨a, ws, pointer, values', by simp [inspect, cell, tagOf, grinNodeTag]⟩
      refine chosen (bind_eq first (bind_eq default rfl)) ?_
      rw [maybe_or]
      cases found : ((items alternatives).find? (dataTest name)).or ((items alternatives).find? fun a => isDefault (grinAltCon a)) with
      | none => exact nothing rfl
      | some alternative =>
        have member := find_mem found
        have altIn := plain alternative member
        have less := altWeight_le member
        simp only [weight] at small
        simp only [maybe, GHC.Internal.Base.bindMaybe]
        cases con : grinAltCon alternative with
        | GrinDataAlt other arity =>
          simp only [length_eq, Option.bind_some, length_test (left := grinAltBinders alternative) (right := fields) (by omega) short]
          cases length : decide ((items (grinAltBinders alternative)).length = (items fields).length) with
          | false => exact nothing rfl
          | true =>
            have length := of_decide_eq_true length
            have reps := zipWith_eq (f := fun a0 => some fun a1 => sameRep a0 a1)
              (g := fun x u => boolean (Grin.sameRep (grinVarRuntimeRep x) (grinValueRuntimeRep u)))
              (fun x u => repEq_eq _ _) (grinAltBinders alternative) fields
            have both := foldr_eq (f := fun a0 => some fun a1 => some (GHC.Classes.«&&» a0 a1)) (g := GHC.Classes.«&&»)
              (start := GHC.Types.Bool.True) (list := haskell (List.zipWith
                (fun x u => boolean (Grin.sameRep (grinVarRuntimeRep x) (grinValueRuntimeRep u)))
                (items (grinAltBinders alternative)) (items fields))) fun _ _ _ => rfl
            simp only [show boolean true = .True from rfl, reps, both, Option.bind_some]
            generalize List.foldr _ _ _ = answer
            cases answer with
            | False => exact nothing rfl
            | True =>
              refine chosen (bind_eq (zip_eq _ _) rfl) ?_
              refine finish member length fieldsIn (fun {P ρ H} ok => ?_)
                (bind_eq (copies_eq (by simp [items])) rfl)
              obtain ⟨a, ws, pointer, values', seen⟩ := semantic ok
              refine ⟨_, _, ws, pointer, seen, values', ?_⟩
              rcases select_data (name := name) (w := .loc a) (ws := ws) last plain found with ⟨_, choice⟩ | ⟨other, _⟩
              · exact choice (length.trans (values_length values'))
              · simp [con, isDefault] at other
        | _ =>
          have noBinders := altIn.plain (by simp [con, isData])
          refine chosen (a := GHC.Prim.Base.Maybe (GHC.Types.«[]» (GHC.Tuple.Tuple2 GrinVar GrinValue))) rfl ?_
          refine finish (fields := []) member (by simp [noBinders, items]) (by simp) (fun {P ρ H} ok => ?_)
            (bind_eq (copies_eq (by simp [items, noBinders])) rfl)
          obtain ⟨a, ws, pointer, values', seen⟩ := semantic ok
          refine ⟨_, _, [], pointer, seen, rfl, ?_⟩
          rcases select_data (name := name) (w := .loc a) (ws := ws) last plain found with ⟨data, _⟩ | ⟨_, _, choice⟩
          · simp [con, isData] at data
          · exact choice

/-! ## The claims in an alternative -/

/-- The variables that have the scrutinee as their value. -/
def matchedVars (v : GrinValue) (binder : GrinVar) : List GrinVar :=
  binder :: match v with
    | .GrinVarValue x => [x]
    | _ => []

/-- The claims `know x n` for each variable of a list. -/
inductive KnowsAll (n : GrinNode) : List GrinVar → Env → Env → Prop
  | nil : KnowsAll n [] env env
  | cons : Knows x n env env₁ → KnowsAll n xs env₁ env' → KnowsAll n (x :: xs) env env'

/-- The claims `evaluated x` for each variable of a list. -/
inductive EvaluatesAll : List GrinVar → Env → Env → Prop
  | nil : EvaluatesAll [] env env
  | cons : Evaluates x env env₁ → EvaluatesAll xs env₁ env' → EvaluatesAll (x :: xs) env env'

/-- The claims that an alternative adds. -/
inductive AltAdded (env : Env) (v : GrinValue) (binder : GrinVar) (alternative : GrinAlt) : Env → Prop
  | nothing : AltAdded env v binder alternative env
  | node : grinAltCon alternative = .GrinDataAlt name arity → Forgets (matchedVars v binder) env env₁ →
      KnowsAll (pointerNode (.«(,)» name (grinAltBinders alternative))) (matchedVars v binder) env₁ env' →
      AltAdded env v binder alternative env'
  | evaluated : Forgets (matchedVars v binder) env env₁ → EvaluatesAll (matchedVars v binder) env₁ env' →
      AltAdded env v binder alternative env'

theorem matched_in (scrutinee : ValueIn S v) (member : x ∈ matchedVars v binder) : key x ∈ S.add [binder] := by
  simp only [matchedVars, List.mem_cons] at member
  rcases member with rfl | member
  · exact key_added (.head _)
  · cases v <;> simp at member
    subst member
    exact List.mem_append_right _ scrutinee

/-! Claims about each variable of a list. -/

theorem know_all {n : GrinNode} (fields : ∀ v ∈ items (grinNodeFields n), ValueIn S v)
    (short : (items (grinNodeFields n)).length < limit) (small : Space S) {f : Env → Option (GrinVar → Option Env)}
    (step : ∀ env x, (f env).bind (fun g => g x) = know x n env) : ∀ {xs : GHC.Types.«[]» GrinVar} {env : Env}, EnvIn env S →
    (∀ x ∈ items xs, key x ∈ S) → (envPointers env).count + (items xs).length < limit →
    ∃ env', GHC.Internal.Foldable.«listFoldlEvaluated.loop» Env GrinVar f env xs = some env' ∧ KnowsAll n (items xs) env env' ∧
      EnvIn env' S ∧ (envPointers env').count ≤ (envPointers env).count + (items xs).length := by
  intro xs
  induction xs with
  | «[]» =>
    intro env start _ _
    rw [GHC.Internal.Foldable.«listFoldlEvaluated.loop».eq_def]
    exact ⟨env, rfl, .nil, start, Nat.le_refl _⟩
  | «:» x rest ih =>
    intro env start names room
    simp only [items, List.length_cons, List.mem_cons, forall_eq_or_imp] at names room ⊢
    obtain ⟨env₁, eq, knows, inside₁⟩ := know_spec start names.1 fields short small (by omega)
    have := knows.count
    obtain ⟨env', eq', all, inside, count⟩ := ih inside₁ names.2 (by omega)
    rw [GHC.Internal.Foldable.«listFoldlEvaluated.loop».eq_def]
    exact ⟨env', bind_eq ((step env x).trans eq) eq', .cons knows all, inside, by omega⟩

theorem evaluated_all (small : Space S) {f : Env → Option (GrinVar → Option Env)}
    (step : ∀ env x, (f env).bind (fun g => g x) = evaluated x env) : ∀ {xs : GHC.Types.«[]» GrinVar} {env : Env}, EnvIn env S →
    (∀ x ∈ items xs, key x ∈ S) →
    ∃ env', GHC.Internal.Foldable.«listFoldlEvaluated.loop» Env GrinVar f env xs = some env' ∧ EvaluatesAll (items xs) env env' ∧
      EnvIn env' S ∧ envPointers env' = envPointers env := by
  intro xs
  induction xs with
  | «[]» =>
    intro env start _
    rw [GHC.Internal.Foldable.«listFoldlEvaluated.loop».eq_def]
    exact ⟨env, rfl, .nil, start, rfl⟩
  | «:» x rest ih =>
    intro env start names
    simp only [items, List.mem_cons, forall_eq_or_imp] at names ⊢
    obtain ⟨env₁, eq, evaluates, inside₁⟩ := evaluated_spec start names.1 small
    obtain ⟨env', eq', all, inside, same⟩ := ih inside₁ names.2
    rw [GHC.Internal.Foldable.«listFoldlEvaluated.loop».eq_def]
    exact ⟨env', bind_eq ((step env x).trans eq) eq', .cons evaluates all, inside, same.trans evaluates.pointers⟩

theorem know_all_ok (all : KnowsAll n xs env env') (start : EnvOK P env ρ H) (points : ∀ x ∈ xs, Points P H ρ (.GrinVarValue x) n) :
    EnvOK P env' ρ H := by
  induction all with
  | nil => exact start
  | cons knows _ ih => exact ih (know_ok start (points _ (.head _)) knows) fun y member => points y (.tail _ member)

theorem evaluated_all_ok (whnf : Whnf H w) (all : EvaluatesAll xs env env') (start : EnvOK P env ρ H)
    (names : ∀ x ∈ xs, ρ (key x) = some w) : EnvOK P env' ρ H := by
  induction all with
  | nil => exact start
  | cons evaluates _ ih => exact ih (evaluated_ok start (names _ (.head _)) whnf evaluates) fun y member => names y (.tail _ member)

theorem KnowsAll.base (h : KnowsAll n xs env env') : SameBase env env' := by
  induction h with
  | nil => exact ⟨rfl, rfl, rfl⟩
  | cons knows _ ih => exact knows.base.trans ih

theorem EvaluatesAll.base (h : EvaluatesAll xs env env') : SameBase env env' := by
  induction h with
  | nil => exact ⟨rfl, rfl, rfl⟩
  | cons evaluates _ ih => exact evaluates.base.trans ih

theorem AltAdded.base (h : AltAdded env v binder alternative env') : SameBase env env' := by
  cases h with
  | nothing => exact ⟨rfl, rfl, rfl⟩
  | node _ forgets all => exact forgets.base.trans all.base
  | evaluated forgets all => exact forgets.base.trans all.base

/-- `simplifyAlternative` adds correct claims. When the simplifier has a result
for the expression of the alternative, the alternative has a result. -/
theorem simplifyAlternative_added {S : Scope} (scope : EnvIn env S) (scrutinee : ValueIn S v)
    (small : Space ((S.add [binder]).add (items (grinAltBinders alternative))))
    (short : (items (grinAltBinders alternative)).length < limit) (room : (envPointers env).count + 2 < limit) :
    ∃ env', AltAdded env v binder alternative env' ∧ EnvIn env' ((S.add [binder]).add (items (grinAltBinders alternative))) ∧
      (envPointers env').count ≤ (envPointers env).count + 2 ∧
      ∀ rhs fv, simplifyExpr env' (grinAltRhs alternative) = some (.«(,)» rhs fv) →
        SetIn ((S.add [binder]).add (items (grinAltBinders alternative))) fv →
        ∃ fv', simplifyAlternative env v binder alternative =
            some (.«(,)» (.GrinAlt (grinAltCon alternative) (grinAltBinders alternative) rhs) fv') ∧ SetIn S fv' ∧
          ∀ k, In fv' k ↔ In fv k ∧ ∀ x ∈ binder :: items (grinAltBinders alternative), key x ≠ k := by
  have larger : EnvIn env ((S.add [binder]).add (items (grinAltBinders alternative))) :=
    scope.mono fun k inside => List.mem_append_right _ (List.mem_append_right _ inside)
  have names : ∀ x ∈ matchedVars v binder, key x ∈ (S.add [binder]).add (items (grinAltBinders alternative)) :=
    fun x member => List.mem_append_right _ (matched_in scrutinee member)
  have two : (matchedVars v binder).length ≤ 2 := by cases v <;> simp [matchedVars]
  -- The Haskell list of the variables.
  obtain ⟨matched, list, same⟩ : ∃ matched, (GHC.Types.«[]».«:» binder (match v with
      | .GrinVarValue x => .«:» x .«[]»
      | _ => .«[]»)) = matched ∧ items matched = matchedVars v binder := ⟨_, rfl, by cases v <;> rfl⟩
  have boxed : «$fEqGrinRep$c/=» (grinValueRuntimeRep v) liftedGrinRep =
      some (boolean !sameRep (grinValueRuntimeRep v) liftedGrinRep) := by
    simp only [«$fEqGrinRep$c/=», repEq_eq, Option.bind_some, boolean_not]
  rw [simplifyAlternative.eq_def]
  dsimp only
  erw [list, boxed]
  generalize chosen : Option.bind (some (boolean !sameRep (grinValueRuntimeRep v) liftedGrinRep)) _ = result
  have claims : ∃ env', result = some env' ∧ AltAdded env v binder alternative env' ∧
      EnvIn env' ((S.add [binder]).add (items (grinAltBinders alternative))) ∧
      (envPointers env').count ≤ (envPointers env).count + 2 := by
    subst chosen
    rw [Option.bind_some]
    cases sameRep (grinValueRuntimeRep v) liftedGrinRep with
    | false => exact ⟨env, rfl, .nothing, larger, by omega⟩
    | true =>
      obtain ⟨env₁, eq, forgets, inside₁⟩ := forget_spec (xs := matched) larger (same ▸ names) small (by omega)
      have := forgets.count
      have length : (items matched).length ≤ 2 := same ▸ two
      have evaluating : ∃ env', (forget matched env).bind (fun v_1 => GHC.Internal.Foldable.«listFoldlEvaluated.loop» Env GrinVar
          (fun a4 => some fun a5 => GHC.Internal.Base.flip GrinVar Env Env (fun a0 => some fun a1 => evaluated a0 a1) a4 a5)
          v_1 matched) = some env' ∧ AltAdded env v binder alternative env' ∧
          EnvIn env' ((S.add [binder]).add (items (grinAltBinders alternative))) ∧
          (envPointers env').count ≤ (envPointers env).count + 2 := by
        obtain ⟨env', eq', all, inside, pointers⟩ := evaluated_all small
          (f := fun a4 => some fun a5 => GHC.Internal.Base.flip GrinVar Env Env (fun a0 => some fun a1 => evaluated a0 a1) a4 a5)
          (fun _ _ => rfl) (xs := matched) inside₁ (same ▸ names)
        exact ⟨env', bind_eq eq eq', .evaluated (same ▸ forgets) (same ▸ all), inside, by rw [pointers]; omega⟩
      cases con : grinAltCon alternative with
      | GrinDataAlt name arity =>
        obtain ⟨env', eq', all, inside, count⟩ := know_all (n := pointerNode (.«(,)» name (grinAltBinders alternative)))
          (S := (S.add [binder]).add (items (grinAltBinders alternative))) (by
            simp only [pointerNode, grinNodeFields, pairValue, items_haskell, List.mem_map]
            rintro _ ⟨y, bound, rfl⟩
            exact key_added bound)
          (by simpa [pointerNode, grinNodeFields, pairValue] using short) small
          (f := fun current => some fun x => know x (pointerNode (.«(,)» name (grinAltBinders alternative))) current)
          (fun _ _ => rfl) (xs := matched) inside₁ (same ▸ names) (by omega)
        refine ⟨env', ?_, .node con (same ▸ forgets) (same ▸ all), inside, by omega⟩
        refine bind_eq eq (Eq.trans ?_ eq')
        simp only [map_eq (f := fun a0 => some («$WGrinVarValue» a0)) (g := GrinValue.GrinVarValue) (fun _ _ => rfl),
          Lazy.force, Option.bind_some]
        rfl
      | _ => exact evaluating
  clear chosen
  obtain ⟨env', rfl, added, inside, count⟩ := claims
  refine ⟨env', added, inside, count, fun rhs fv simplified free => ?_⟩
  have free : SetIn (S.add (items (.«:» binder (grinAltBinders alternative)))) fv := free.mono fun k has => by
    simp only [Scope.add, items, List.map_cons, List.map_nil, List.cons_append, List.nil_append, List.mem_append,
      List.mem_cons] at has ⊢
    rcases has with has | has | has
    · exact .inr (.inl has)
    · exact .inl has
    · exact .inr (.inr has)
  obtain ⟨bound, u, eq₁, eq₂, good, has⟩ := free.without (by
    unfold Space at small ⊢
    simp only [Scope.length_add, items, List.length_cons, List.length_nil] at small ⊢
    omega)
  refine ⟨u, bind_eq (bind_eq rfl simplified) (bind_eq (bind_eq eq₁ eq₂) ?_), good, has⟩
  cases alternative
  rfl

theorem inspect_whnf (seen : inspect H w = some i) : Whnf H w := by
  cases w with
  | lit => trivial
  | loc a =>
    simp only [inspect] at seen
    split at seen
    · next cell => exact ⟨_, _, cell⟩
    · simp at seen

theorem altAdded_ok (ok : EnvOK P env ρ H) (scope : EnvIn env S) (scrutinee : ValueIn S v)
    (fresh : Fresh S [binder]) (altIn : AltIn E (S.add [binder]) v alternative) (found : value P ρ v = some w)
    (seen : inspect H w = some i) (matched : matchAlt w i alternative = some fields)
    (added : AltAdded env v binder alternative env') :
    EnvOK P env' ((ρ.set binder w).bind (items (grinAltBinders alternative)) fields) H := by
  have start : EnvOK P env ((ρ.set binder w).bind (items (grinAltBinders alternative)) fields) H :=
    (ok.bind (ws := [w]) scope fresh).bind (scope.mono fun _ => List.mem_append_right _) altIn.fresh
  have names : ∀ x ∈ matchedVars v binder,
      ((ρ.set binder w).bind (items (grinAltBinders alternative)) fields) (key x) = some w := by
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
  | evaluated forgets all => exact evaluated_all_ok (inspect_whnf seen) all (forget_ok start forgets) names
  | @node name arity env₁ _ con forgets all =>
    -- The scrutinee points at the node that the alternative names.
    have node : ∃ a, w = .loc a ∧ H[a]? = some (.node (.con (nameOf name) 0) fields) ∧
        (items (grinAltBinders alternative)).length = fields.length := by
      cases w with
      | lit => simp only [inspect, Option.some.injEq] at seen; subst seen; simp [matchAlt, con] at matched
      | loc a =>
        simp only [inspect] at seen
        split at seen
        · next tag ws cell =>
          cases seen
          simp only [matchAlt, con] at matched
          split at matched <;> simp only [reduceCtorEq, Inspected.node.injEq] at *
          next same =>
          obtain ⟨rfl, rfl⟩ := same
          cases ‹GrinAltCon.GrinDataAlt _ _ = _›
          split at matched
          · next equal =>
            obtain ⟨rfl, rfl, length⟩ := equal
            cases matched
            exact ⟨a, rfl, cell, length.symm⟩
          · simp at matched
        · simp at seen
    obtain ⟨a, rfl, cell, length⟩ := node
    refine know_all_ok all (forget_ok start forgets) fun x member => ⟨a, fields, names x member, ?_, _, cell, rfl⟩
    simp only [pointerNode, grinNodeFields, pairValue, items_haskell]
    exact values_bound altIn.fresh.1 length

/-- A default alternative alone is a bind of the scrutinee. -/
theorem exec_default (found : value P ρ v = some w) (seen : inspect H w = some i) :
    exec P L ρ (copies [binder] [v] rhs) H = exec P L ρ (.GrinCase v binder (.«:» (.GrinAlt .GrinDefaultAlt .«[]» rhs) .«[]»)) H := by
  rw [exec_case (alternative := .GrinAlt .GrinDefaultAlt .«[]» rhs) (fields := []) found seen
    (by simp [items, select, matchAlt, grinAltCon, grinAltBinders]), copies, exec, exec]
  simp [items, values, found, Res.andThen, Rho.bind, copies, grinAltBinders, grinAltRhs]

end Grin
