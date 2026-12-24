import Grin.Invariant
import Grin.Relation

/-!
# Equal code has related results

`exec_equal`: an expression has related results in two environments, when the
values of its free variables are related. The simplifier keeps many
expressions, and this theorem is the reason that these are correct.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis

variable {P P' : Program} {Inv : Heap → Prop} {R R₁ : Rel} {L L' : Level}

/-! ## Environments -/

/-- The two environments have related values for the variables with the
property `K`. -/
def ERel (R : Rel) (K : String × Int → Prop) (ρ ρ' : Rho) : Prop :=
  ∀ k, K k → ∀ w, ρ k = some w → ∃ w', ρ' k = some w' ∧ VRel R w w'

/-- The variables of a set. -/
def In (fv : Hs.Set GrinVar) (k : String × Int) : Prop := ∃ x, fv.Has x ∧ key x = k

theorem has_key {fv : Hs.Set GrinVar} (h : fv.Has x) (same : key x = key y) : fv.Has y :=
  (Hs.Set.has_congr (compare_eq.mpr same)).mp h

theorem in_key : In fv (key x) ↔ fv.Has x :=
  ⟨fun ⟨_, has, same⟩ => has_key has same, fun has => ⟨x, has, rfl⟩⟩

theorem ERel.sub (h : ERel R K ρ ρ') (fewer : ∀ k, K' k → K k) (more : R.Sub R₁) :
    ERel R₁ K' ρ ρ' := fun k has w found =>
  let ⟨w', found', rel⟩ := h k (fewer k has) w found
  ⟨w', found', rel.mono more⟩

theorem Rho.bind_related {ρ ρ' : Rho} (results : VRels R ws ws') (length : xs.length = ws.length)
    (h : (∀ x ∈ xs, key x ≠ k) → ∀ w, ρ k = some w → ∃ w', ρ' k = some w' ∧ VRel R w w') :
    ∀ w, (ρ.bind xs ws) k = some w → ∃ w', (ρ'.bind xs ws') k = some w' ∧ VRel R w w' := by
  induction xs generalizing ws ws' ρ ρ' with
  | nil => exact h (by simp)
  | cons x xs ih =>
    match ws, ws', results with
    | [], _, _ => simp at length
    | w₀ :: ws, w₀' :: ws', results =>
      refine ih results.2 (Nat.succ.inj length) fun other => ?_
      simp only [Rho.set]
      split
      · intro w found; cases found; exact ⟨w₀', rfl, results.1⟩
      · next different =>
        refine h fun y member => ?_
        cases member with
        | head => exact fun same => different same.symm
        | tail _ member => exact other y member

/-- The environment after a bind. -/
theorem ERel.bind (h : ERel R (In (Hs.Set.difference fv (Hs.Set.fromList xs))) ρ ρ') (results : VRels R ws ws')
    (length : xs.length = ws.length) : ERel R (In fv) (ρ.bind xs ws) (ρ'.bind xs ws') := by
  rintro k ⟨x, has, rfl⟩
  refine Rho.bind_related results length fun other => h _ (in_key.mpr ?_)
  simp only [Hs.Set.has_difference, Hs.Set.has_fromList, compare_eq, not_exists, not_and]
  exact ⟨has, other⟩

/-- The environment after a bind, when all variables are related. -/
theorem ERel.bind_all (h : ERel R (fun _ => True) ρ ρ') (results : VRels R ws ws') :
    ERel R (fun _ => True) (ρ.bind xs ws) (ρ'.bind xs ws') := by
  induction xs generalizing ws ws' ρ ρ' with
  | nil => exact h
  | cons x xs ih =>
    match ws, ws', results with
    | [], [], _ => exact h
    | w₀ :: ws, w₀' :: ws', results =>
      refine ih (fun k _ w found => ?_) results.2
      simp only [Rho.set] at found ⊢
      split
      · next same => simp only [same, ite_true] at found; cases found; exact ⟨w₀', rfl, results.1⟩
      · next other => simp only [other, ite_false] at found; exact h k trivial w found

theorem has_freeValueVars : (freeValueVars v).Has x ↔ ∃ y, v = .GrinVarValue y ∧ key y = key x := by
  cases v <;> simp [freeValueVars, compare_eq]

theorem value_related (set : Setting P P' Inv) (conf : Conf P Inv R H H') (env : ERel R K ρ ρ')
    (has : ∀ x, (freeValueVars v).Has x → K (key x)) (found : value P ρ v = some w) :
    ∃ w', value P' ρ' v = some w' ∧ VRel R w w' := by
  cases v with
  | GrinVarValue x => exact env (key x) (has x (has_freeValueVars.mpr ⟨x, rfl, rfl⟩)) w found
  | GrinGlobalValue g => exact ⟨w, by simpa [value, set.globals] using found, conf.globals g w found⟩
  | GrinLitValue l => cases found; exact ⟨_, rfl, rfl⟩

theorem values_related (set : Setting P P' Inv) (conf : Conf P Inv R H H') (env : ERel R K ρ ρ')
    (has : ∀ x, (GHC.Internal.Foldable.foldMap freeValueVars vs).Has x → K (key x)) (found : values P ρ vs = some ws) :
    ∃ ws', values P' ρ' vs = some ws' ∧ VRels R ws ws' := by
  induction vs generalizing ws with
  | nil => cases found; exact ⟨[], rfl, trivial⟩
  | cons v vs ih =>
    simp only [values] at found ⊢
    split at found
    · next first rest =>
      cases found
      obtain ⟨w', first', rel⟩ := value_related set conf env
        (fun x h => has x (Hs.Set.has_foldMap.mpr ⟨v, .head _, h⟩)) first
      obtain ⟨ws', rest', rels⟩ := ih (fun x h => has x (by
        obtain ⟨u, member, h⟩ := Hs.Set.has_foldMap.mp h
        exact Hs.Set.has_foldMap.mpr ⟨u, .tail _ member, h⟩)) rest
      exact ⟨w' :: ws', by simp [first', rest'], rel, rels⟩
    · simp at found

/-! ## Alternatives -/

def IRel (R : Rel) : Inspected → Inspected → Prop
  | .lit l, .lit l' => l = l'
  | .node tag ws, .node tag' ws' => tag = tag' ∧ VRels R ws ws'
  | _, _ => False

theorem inspect_related (h : HRel R H H') (rel : VRel R w w') (seen : inspect H w = some i) :
    ∃ i', inspect H' w' = some i' ∧ IRel R i i' := by
  match w, w', rel with
  | .lit l, .lit l', rel => cases seen; exact ⟨_, rfl, rel⟩
  | .loc a, .loc b, r =>
    obtain ⟨c, c', at₁, at₂, rel⟩ := h.cells a b r
    simp only [inspect, at₁] at seen
    simp only [inspect, at₂]
    cases c <;> simp only [reduceCtorEq, Option.some.injEq] at seen
    cases c' <;> simp only [CRel] at rel
    subst seen
    exact ⟨_, rfl, rel⟩

/-- A related value matches the same alternatives. -/
theorem matchAlt_related {alternative alternative' : GrinAlt} (rel : VRel R w w') (seen : IRel R i i')
    (con : alternative'.grinAltCon = alternative.grinAltCon)
    (binders : alternative'.grinAltBinders = alternative.grinAltBinders) :
    match matchAlt w i alternative with
    | some fields => ∃ fields', matchAlt w' i' alternative' = some fields' ∧ VRels R fields fields'
    | none => matchAlt w' i' alternative' = none := by
  obtain ⟨c, xs, rhs⟩ := alternative
  obtain ⟨c', xs', rhs'⟩ := alternative'
  simp only at con binders
  subst con binders
  unfold matchAlt
  simp only []
  cases c' with
  | GrinDefaultAlt =>
    refine ⟨_, rfl, ?_⟩
    induction xs' with
    | nil => trivial
    | cons x xs ih => exact ⟨rel, ih⟩
  | GrinLitAlt l =>
    match i, i', seen with
    | .lit _, .lit _, rfl => split <;> simp_all [VRels]
    | .node _ _, .node _ _, _ => rfl
  | GrinDataAlt name _ =>
    match i, i', seen with
    | .lit _, .lit _, _ => rfl
    | .node tag ws, .node _ ws', ⟨rfl, fields⟩ =>
      cases tag with
      | GrinConstructor actual remaining =>
        by_cases zero : remaining = 0
        · subst zero
          simp only [← fields.length]
          by_cases same : name = actual ∧ ws.length = xs'.length
          · simp [same, fields]
          · simp [same]
        · split
          · next matched => split at matched <;> simp_all
          · split <;> simp_all
      | _ => rfl

/-- Two lists with related elements. -/
def Pairs (Q : α → β → Prop) : List α → List β → Prop
  | [], [] => True
  | x :: xs, y :: ys => Q x y ∧ Pairs Q xs ys
  | _, _ => False

theorem execAlts_related (rel : VRel R w w') (seen : IRel R i i')
    (h : Pairs (fun alternative alternative' : GrinAlt =>
      alternative'.grinAltCon = alternative.grinAltCon ∧
      alternative'.grinAltBinders = alternative.grinAltBinders ∧
      ∀ fields fields', matchAlt w i alternative = some fields → VRels R fields fields' →
        Related P Inv R (exec P L (ρ.bind alternative.grinAltBinders fields) alternative.grinAltRhs H)
          (exec P' L' (ρ'.bind alternative.grinAltBinders fields') alternative'.grinAltRhs H'))
      alternatives alternatives') :
    Related P Inv R (execAlts P L ρ w i alternatives H) (execAlts P' L' ρ' w' i' alternatives' H') := by
  induction alternatives generalizing alternatives' with
  | nil => trivial
  | cons alternative rest ih =>
    match alternatives', h with
    | alternative' :: rest', ⟨⟨con, binders, same⟩, h⟩ =>
      have both := matchAlt_related rel seen con binders
      rw [execAlts, execAlts]
      split
      · next fields matched =>
        rw [matched] at both
        obtain ⟨fields', matched', fieldsRel⟩ := both
        rw [matched']
        have := same fields fields' matched fieldsRel
        cases alternative
        cases alternative'
        simp only [execAlt]
        simp only at binders
        subst binders
        exact this
      · next matched =>
        rw [matched] at both
        simp only [both]
        exact ih h

/-! ## The theorems -/

/-- An expression without parts. -/
def Atomic : GrinExpr → Prop
  | .GrinBind _ _ _ | .GrinCase _ _ _ => False
  | _ => True

theorem atomic_related (set : Setting P P' Inv) (levels : LevelRel P P' Inv L L') (ok : LevelOK L)
    (conf : Conf P Inv R H H') (env : ERel R K ρ ρ') (atomic : Atomic e)
    (has : ∀ x, (freeExprVars e).Has x → K (key x)) :
    Related P Inv R (exec P L ρ e H) (exec P' L' ρ' e H') := by
  have later : ∀ {ws H₁}, exec P L ρ e H = .ok ws H₁ → Heap.Later H H₁ := exec_later set.keeps ok e
  cases e <;> simp only [Atomic] at atomic <;> simp only [exec] at later ⊢ <;>
    simp only [freeExprVars, freeNodeVars] at has <;> try trivial
  case GrinConstant =>
    split
    · next found =>
      obtain ⟨ws', found', rel⟩ := values_related set conf env has found
      simp only [found']
      exact ⟨R, .refl _, conf, rel⟩
    · trivial
  case GrinStore =>
    split
    · next found =>
      obtain ⟨ws', found', rel⟩ := values_related set conf env has found
      simp only [found'] at later ⊢
      exact ⟨_, .add, conf.sub .add (conf.heap.alloc (.stored rel)) (set.inv conf.inv (.append _ _)),
        .inr ⟨rfl, rfl⟩, trivial⟩
    · trivial
  case GrinFetch =>
    split
    · next found =>
      obtain ⟨w', found', rel⟩ := value_related set conf env has found
      match w', rel with
      | .loc b, r =>
        obtain ⟨c, c', at₁, at₂, rel⟩ := conf.heap.cells _ _ r
        simp only [found', at₁, at₂, Option.bind_some]
        split
        · next read =>
          obtain ⟨ws', read', fields⟩ := rel.fetched read
          simp only [read']
          exact ⟨R, .refl _, conf, fields⟩
        · trivial
    · trivial
  case GrinCall =>
    split
    · next found =>
      obtain ⟨ws', found', rel⟩ := values_related set conf env has found
      simp only [found']
      exact callWith_related set levels conf rel
    · trivial
  case GrinPrimitiveCall =>
    split
    · next found =>
      obtain ⟨ws', found', rel⟩ := values_related set conf env has found
      simp only [found', set.prim]
      split
      · next result =>
        obtain ⟨R₁, rs', H₁', result', more, heap, results⟩ := set.respects conf.heap rel result
        simp only [result']
        exact ⟨R₁, more, conf.sub more heap (set.inv conf.inv (set.keeps _ _ _ _ _ result)), results⟩
      · trivial
    · trivial
  case GrinEval =>
    split
    · next found =>
      obtain ⟨w', found', rel⟩ := value_related set conf env has found
      simp only [found']
      exact evalWith_related set levels conf rel
    · trivial

theorem pairs_self (h : ∀ x ∈ xs, Q x x) : Pairs Q xs xs := by
  induction xs with
  | nil => trivial
  | cons x xs ih => exact ⟨h x (.head _), ih fun y member => h y (.tail _ member)⟩

/-- Equal code has related results when all variables are related. -/
theorem exec_equal (set : Setting P P' Inv) (levels : LevelRel P P' Inv L L') (ok : LevelOK L) :
    ∀ (e : GrinExpr) {R ρ ρ' H H'}, Conf P Inv R H H' → ERel R (fun _ => True) ρ ρ' →
      Related P Inv R (exec P L ρ e H) (exec P' L' ρ' e H') := by
  intro e
  induction h : sizeOf e using Nat.strongRecOn generalizing e with
  | _ size ih =>
    intro R ρ ρ' H H' conf env
    by_cases atomic : Atomic e
    · exact atomic_related set levels ok conf env atomic fun _ _ => trivial
    · cases e <;> simp only [Atomic, not_true] at atomic
      case GrinBind xs e body =>
        rw [exec, exec]
        refine .andThen (ih _ (by simp at h; omega) e rfl conf env) fun _ _ more conf results => ?_
        rw [← results.length]
        split
        · exact ih _ (by simp at h; omega) body rfl conf ((env.sub (fun _ h => h) more).bind_all results)
        · trivial
      case GrinCase v binder alternatives =>
        rw [exec, exec]
        split
        · next w found =>
          obtain ⟨w', found', rel⟩ := value_related set conf env (fun _ _ => trivial) found
          simp only [found']
          split
          · next i seen =>
            obtain ⟨i', seen', inspected⟩ := inspect_related conf.heap rel seen
            simp only [seen']
            refine execAlts_related rel inspected (pairs_self fun alternative member =>
              ⟨rfl, rfl, fun fields fields' _ results => ?_⟩)
            have := smaller_rhs member
            refine ih _ (by simp at h; omega) _ rfl conf (.bind_all ?_ results)
            exact env.bind_all (xs := [binder]) (ws := [w]) (ws' := [w']) ⟨rel, trivial⟩
          · trivial
        · trivial

end Grin
