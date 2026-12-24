import Grin.Evaluator
import Grin.Heap

/-!
# A relation between two heaps

The simplifier removes stores and shares equal nodes. The source and the
target then have different addresses. A relation `R` between the addresses of
the source and the addresses of the target replaces the equality of heaps.

`HRel R H H'` says that related cells have the same form, and that their
fields are related. One target node can have many source nodes. This is the
result of sharing. A cell that can change has only one partner.
-/

namespace Grin

open Aihc.Grin.Syntax

/-! ## Values and cells -/

/-- A relation between source addresses and target addresses. -/
abbrev Rel := Addr → Addr → Prop

/-- Equal literals, or related addresses. -/
def VRel (R : Rel) : Val → Val → Prop
  | .lit l, .lit l' => l = l'
  | .loc a, .loc b => R a b
  | _, _ => False

def VRels (R : Rel) : List Val → List Val → Prop
  | [], [] => True
  | w :: ws, w' :: ws' => VRel R w w' ∧ VRels R ws ws'
  | _, _ => False

/-- A cell that never changes. -/
def Cell.IsNode : Cell → Prop
  | .node _ _ => True
  | _ => False

/-- The two cells have the same form. -/
def CRel (R : Rel) : Cell → Cell → Prop
  | .node tag ws, .node tag' ws' => tag = tag' ∧ VRels R ws ws'
  | .susp f ws, .susp f' ws' => f = f' ∧ VRels R ws ws'
  | .ind a, .ind b => R a b
  | .blackhole, .blackhole => True
  | .entered, .entered => True
  | _, _ => False

/-- The relation between a source heap and a target heap. -/
structure HRel (R : Rel) (H H' : Heap) : Prop where
  cells : ∀ a b, R a b → ∃ c c' : Cell, H[a]? = some c ∧ H'[b]? = some c' ∧ CRel R c c'
  /-- A source cell that can change has one partner. -/
  left : ∀ a b b' (c : Cell), R a b → R a b' → H[a]? = some c → ¬c.IsNode → b = b'
  /-- A target cell that can change has one partner. -/
  right : ∀ a a' b (c : Cell), R a b → R a' b → H[a]? = some c → ¬c.IsNode → a = a'

/-- `R₁` has all pairs of `R`. -/
def Rel.Sub (R R₁ : Rel) : Prop := ∀ a b, R a b → R₁ a b

theorem Rel.Sub.refl (R : Rel) : R.Sub R := fun _ _ h => h
theorem Rel.Sub.trans {R₁ R₂ R₃ : Rel} (h : R₁.Sub R₂) (h' : R₂.Sub R₃) : R₁.Sub R₃ :=
  fun a b r => h' a b (h a b r)

theorem VRel.mono {R R₁ : Rel} (more : R.Sub R₁) (h : VRel R w w') : VRel R₁ w w' := by
  cases w <;> cases w' <;> first | exact h | exact more _ _ h

theorem VRels.mono {R R₁ : Rel} (more : R.Sub R₁) (h : VRels R ws ws') : VRels R₁ ws ws' := by
  induction ws generalizing ws' with
  | nil => cases ws' <;> exact h
  | cons w ws ih =>
    cases ws' with
    | nil => exact h
    | cons w' ws' => exact ⟨h.1.mono more, ih h.2⟩

theorem VRels.length (h : VRels R ws ws') : ws.length = ws'.length := by
  induction ws generalizing ws' with
  | nil => cases ws' <;> simp_all [VRels]
  | cons w ws ih =>
    cases ws' with
    | nil => exact h.elim
    | cons w' ws' => simp [ih h.2]

theorem CRel.mono {R R₁ : Rel} (more : R.Sub R₁) (h : CRel R c c') : CRel R₁ c c' := by
  cases c <;> cases c' <;> simp only [CRel] at h ⊢ <;>
    first
      | exact ⟨h.1, h.2.mono more⟩
      | exact more _ _ h
      | exact h

theorem CRel.isNode (h : CRel R c c') : c.IsNode ↔ c'.IsNode := by
  cases c <;> cases c' <;> simp_all [CRel, Cell.IsNode]

theorem CRel.stored (h : VRels R ws ws') : CRel R (storedCell tag ws) (storedCell tag ws') := by
  cases tag <;> exact ⟨rfl, h⟩

/-- A cell that a fetch can read has a partner with the same tag. -/
theorem CRel.fetched (h : CRel R c c') (read : fetched tag c = some ws) :
    ∃ ws', Grin.fetched tag c' = some ws' ∧ VRels R ws ws' := by
  obtain rfl := fetched_iff.mp read
  cases tag <;> cases c' <;> simp only [CRel, storedCell] at h
  all_goals
    obtain ⟨rfl, fields⟩ := h
    exact ⟨_, fetched_iff.mpr rfl, fields⟩

/-! ## Changes of the heaps -/

theorem HRel.inside (h : HRel R H H') (r : R a b) : a < H.length ∧ b < H'.length := by
  obtain ⟨c, c', cell, cell', _⟩ := h.cells a b r
  exact ⟨(List.getElem?_eq_some_iff.mp cell).1, (List.getElem?_eq_some_iff.mp cell').1⟩

/-- The source allocates a cell that the target does not have. -/
theorem HRel.append (h : HRel R H H') (extra : Heap) : HRel R (H ++ extra) H' := by
  have old : ∀ {a b}, R a b → (H ++ extra)[a]? = H[a]? := fun r =>
    List.getElem?_append_left (h.inside r).1
  exact ⟨fun a b r => old r ▸ h.cells a b r, fun a b b' c r r' cell => h.left a b b' c r r' (old r ▸ cell),
    fun a a' b c r r' cell => h.right a a' b c r r' (old r ▸ cell)⟩

/-- `R` with one more pair. -/
def Rel.add (R : Rel) (a b : Addr) : Rel := fun x y => R x y ∨ (x = a ∧ y = b)

theorem Rel.Sub.add {R : Rel} : R.Sub (R.add a b) := fun _ _ r => .inl r

/-- The two sides allocate related cells. -/
theorem HRel.alloc (h : HRel R H H') (cell : CRel R c c') :
    HRel (R.add H.length H'.length) (H ++ [c]) (H' ++ [c']) := by
  have old : ∀ {a b}, R a b → (H ++ [c])[a]? = H[a]? ∧ (H' ++ [c'])[b]? = H'[b]? := fun r =>
    ⟨List.getElem?_append_left (h.inside r).1, List.getElem?_append_left (h.inside r).2⟩
  constructor
  · rintro a b (r | ⟨rfl, rfl⟩)
    · obtain ⟨d, d', at₁, at₂, rel⟩ := h.cells a b r
      exact ⟨d, d', (old r).1 ▸ at₁, (old r).2 ▸ at₂, rel.mono .add⟩
    · exact ⟨c, c', by simp, by simp, cell.mono .add⟩
  · rintro a b b' d (r | ⟨rfl, rfl⟩) (r' | ⟨same, rfl⟩) at₁ notNode
    · exact h.left a b b' d r r' ((old r).1 ▸ at₁) notNode
    · exact absurd (h.inside r).1 (same ▸ Nat.lt_irrefl _)
    · exact absurd (h.inside r').1 (Nat.lt_irrefl _)
    · rfl
  · rintro a a' b d (r | ⟨rfl, rfl⟩) (r' | ⟨rfl, same⟩) at₁ notNode
    · exact h.right a a' b d r r' ((old r).1 ▸ at₁) notNode
    · exact absurd (h.inside r).2 (same ▸ Nat.lt_irrefl _)
    · exact absurd (h.inside r').2 (Nat.lt_irrefl _)
    · rfl

/-- The source allocates a node, and the target uses an equal node. -/
theorem HRel.share (h : HRel R H H') (r₀ : R a₀ b₀) (cell : H[a₀]? = some c) (isNode : c.IsNode) :
    HRel (R.add H.length b₀) (H ++ [c]) H' := by
  have old : ∀ {a b}, R a b → (H ++ [c])[a]? = H[a]? := fun r => List.getElem?_append_left (h.inside r).1
  obtain ⟨d, d', at₀, at₀', rel₀⟩ := h.cells a₀ b₀ r₀
  cases cell.symm.trans at₀
  constructor
  · rintro a b (r | ⟨rfl, rfl⟩)
    · obtain ⟨d, d', at₁, at₂, rel⟩ := h.cells a b r
      exact ⟨d, d', old r ▸ at₁, at₂, rel.mono .add⟩
    · exact ⟨c, d', by simp, at₀', rel₀.mono .add⟩
  · rintro a b b' d (r | ⟨rfl, rfl⟩) (r' | ⟨same, rfl⟩) at₁ notNode
    · exact h.left a b b' d r r' (old r ▸ at₁) notNode
    · exact absurd (h.inside r).1 (same ▸ Nat.lt_irrefl _)
    · exact absurd (h.inside r').1 (Nat.lt_irrefl _)
    · rfl
  · rintro a a' b d (r | ⟨rfl, rfl⟩) (r' | ⟨rfl, same⟩) at₁ notNode
    · exact h.right a a' b d r r' (old r ▸ at₁) notNode
    · -- The partner of `b₀` is a node.
      subst same
      obtain ⟨e, e', at₂, at₂', rel⟩ := h.cells a _ r
      cases at₀'.symm.trans at₂'
      cases ((old r).symm.trans at₁).symm.trans at₂
      exact absurd (rel.isNode.mpr (rel₀.isNode.mp isNode)) notNode
    · simp at at₁
      exact absurd (at₁ ▸ isNode) notNode
    · rfl

/-- The two sides change related cells. -/
theorem HRel.set (h : HRel R H H') (r : R a b) (cell : H[a]? = some c) (notNode : ¬c.IsNode)
    (new : CRel R d d') : HRel R (H.set a d) (H'.set b d') := by
  obtain ⟨insideA, insideB⟩ := h.inside r
  have same : ∀ {x y}, R x y → (x = a ↔ y = b) := fun r' =>
    ⟨fun e => (h.left a b _ c r (e ▸ r') cell notNode).symm, fun e => (h.right a _ b c r (e ▸ r') cell notNode).symm⟩
  have before : ∀ {x : Nat} {e : Cell}, (H.set a d)[x]? = some e → ¬e.IsNode → ∃ e₀ : Cell, H[x]? = some e₀ ∧ ¬e₀.IsNode := by
    intro x e at₁ notNode'
    by_cases there : a = x
    · subst there; exact ⟨c, cell, notNode⟩
    · rw [List.getElem?_set_ne there] at at₁; exact ⟨e, at₁, notNode'⟩
  constructor
  · intro x y r'
    by_cases there : x = a
    · obtain rfl := (same r').mp there
      subst there
      exact ⟨d, d', by simp [insideA], by simp [insideB], new⟩
    · have there' : y ≠ b := fun e => there ((same r').mpr e)
      rw [List.getElem?_set_ne (Ne.symm there), List.getElem?_set_ne (Ne.symm there')]
      exact h.cells x y r'
  · intro x y y' e r₁ r₂ at₁ notNode'
    obtain ⟨e₀, at₀, notNode₀⟩ := before at₁ notNode'
    exact h.left x y y' e₀ r₁ r₂ at₀ notNode₀
  · intro x x' y e r₁ r₂ at₁ notNode'
    obtain ⟨e₀, at₀, notNode₀⟩ := before at₁ notNode'
    exact h.right x x' y e₀ r₁ r₂ at₀ notNode₀

/-! ## Two programs -/

/-- An assumption about the primitive operations: a result does not depend on
an address. An operation that compares two pointers does not have this
property. -/
def Program.PrimsRespect (P : Program) : Prop :=
  ∀ {R H H' name ws ws' rs H₁}, HRel R H H' → VRels R ws ws' → P.prim name ws H = some (rs, H₁) →
    ∃ R₁ rs' H₁', P.prim name ws' H' = some (rs', H₁') ∧ R.Sub R₁ ∧ HRel R₁ H₁ H₁' ∧ VRels R₁ rs rs'

/-- The source program and the target program. They have the same functions
with different bodies. `Inv` is a property of the source heap that no
evaluation changes. -/
structure Setting (P P' : Program) (Inv : Heap → Prop) : Prop where
  keeps : P.PrimsKeepNodes
  respects : P.PrimsRespect
  prim : P'.prim = P.prim
  globals : P'.globals = P.globals
  functions : ∀ f, (P.functions f).map Prod.fst = (P'.functions f).map Prod.fst
  inv : ∀ {H H'}, Inv H → Heap.Later H H' → Inv H'

/-- The two heaps fit together. -/
structure Conf (P : Program) (Inv : Heap → Prop) (R : Rel) (H H' : Heap) : Prop where
  heap : HRel R H H'
  globals : ∀ g w, P.globals g = some w → VRel R w w
  inv : Inv H

/-- The two evaluations end in the same way, with related results. A runtime
error of the source permits each target. -/
def Related (P : Program) (Inv : Heap → Prop) (R : Rel) : Res → Res → Prop
  | .err, _ => True
  | .timeout, .timeout => True
  | .ok ws H, .ok ws' H' => ∃ R₁, R.Sub R₁ ∧ Conf P Inv R₁ H H' ∧ VRels R₁ ws ws'
  | _, _ => False

/-- The bodies of the functions and the cells have related evaluations. -/
structure LevelRel (P P' : Program) (Inv : Heap → Prop) (L L' : Level) : Prop where
  run : ∀ {f parameters body body' ws ws' R H H'},
    P.functions f = some (parameters, body) → P'.functions f = some (parameters, body') →
    parameters.length = ws.length → Conf P Inv R H H' → VRels R ws ws' →
    Related P Inv R (L.run (Rho.empty.bind parameters ws) body H)
      (L'.run (Rho.empty.bind parameters ws') body' H')
  force : ∀ {a b R H H'}, Conf P Inv R H H' → R a b → Related P Inv R (L.force a H) (L'.force b H')

/-- The facts about the source evaluation alone. -/
structure LevelOK (L : Level) : Prop where
  run : ∀ {ρ e H ws H'}, L.run ρ e H = .ok ws H' → Heap.Later H H'
  force : ∀ {a H ws H'}, L.force a H = .ok ws H' →
    Heap.Later H H' ∧ ∃ b tag vs, ws = [.loc b] ∧ H'[b]? = some (.node tag vs)

variable {P P' : Program} {Inv : Heap → Prop} {R R₁ : Rel} {L L' : Level}

theorem Related.sub (h : Related P Inv R₁ r r') (more : R.Sub R₁) : Related P Inv R r r' := by
  cases r <;> cases r' <;> first | exact h | skip
  obtain ⟨R₂, more', conf, results⟩ := h
  exact ⟨R₂, more.trans more', conf, results⟩

theorem Related.andThen (h : Related P Inv R r r')
    (next : ∀ {ws ws' H H' R₁}, r = .ok ws H → r' = .ok ws' H' → R.Sub R₁ → Conf P Inv R₁ H H' → VRels R₁ ws ws' →
      Related P Inv R₁ (f ws H) (f' ws' H')) :
    Related P Inv R (r.andThen f) (r'.andThen f') := by
  cases r <;> cases r' <;> first | exact h | trivial | skip
  obtain ⟨R₂, more, conf, results⟩ := h
  exact (next rfl rfl more conf results).sub more

theorem Conf.sub (h : Conf P Inv R H H') (more : R.Sub R₁) (heap : HRel R₁ H₁ H₁') (inv : Inv H₁) :
    Conf P Inv R₁ H₁ H₁' :=
  ⟨heap, fun g w found => (h.globals g w found).mono more, inv⟩

/-! ## The source heap after an evaluation -/

theorem callWith_later (ok : LevelOK L) (h : callWith P L f ws H = .ok rs H') : Heap.Later H H' := by
  unfold callWith at h
  repeat' split at h
  · exact ok.run h
  all_goals simp at h

theorem andThen_ok (h : Res.andThen r f = .ok ws H) : ∃ vs H₁, r = .ok vs H₁ ∧ f vs H₁ = .ok ws H := by
  cases r with
  | ok vs H₁ => exact ⟨vs, H₁, rfl, h⟩
  | err | timeout => simp [Res.andThen] at h

theorem updateWith_ok (ok : LevelOK L) (h : updateWith L a vs H = .ok ws H') :
    Heap.Later H H' ∧ ∃ b tag vs, ws = [.loc b] ∧ H'[b]? = some (.node tag vs) := by
  unfold updateWith at h
  split at h
  · next cell =>
    obtain ⟨later, result⟩ := ok.force h
    exact ⟨.trans (.set cell (by simp [Cell.Later])) later, result⟩
  · simp at h

theorem forceWith_ok (ok : LevelOK L) (h : forceWith P L a H = .ok ws H') :
    Heap.Later H H' ∧ ∃ b tag vs, ws = [.loc b] ∧ H'[b]? = some (.node tag vs) := by
  unfold forceWith at h
  split at h
  · next cell => cases h; exact ⟨.refl _, a, _, _, rfl, cell⟩
  · exact ok.force h
  · next cell =>
    obtain ⟨vs, H₁, called, updated⟩ := andThen_ok h
    obtain ⟨later, result⟩ := updateWith_ok ok updated
    exact ⟨.trans (.set cell (.inr (by simp))) (.trans (callWith_later ok called) later), result⟩
  · simp at h

theorem singleResult_ok (h : singleResult vs H = .ok ws H') :
    H' = H ∧ vs = ws ∧ ((∃ l, ws = [.lit l]) ∨ ∃ b tag vs, ws = [.loc b] ∧ H'[b]? = some (.node tag vs)) := by
  unfold singleResult at h
  repeat' split at h
  · cases h; exact ⟨rfl, rfl, .inl ⟨_, rfl⟩⟩
  · next cell => cases h; exact ⟨rfl, rfl, .inr ⟨_, _, _, rfl, cell⟩⟩
  all_goals simp at h

theorem evalWith_ok (ok : LevelOK L) (h : evalWith P L mode w H = .ok ws H') :
    Heap.Later H H' ∧ ((∃ l, ws = [.lit l]) ∨ ∃ b tag vs, ws = [.loc b] ∧ H'[b]? = some (.node tag vs)) := by
  unfold evalWith at h
  repeat' split at h
  · cases h; exact ⟨.refl _, .inl ⟨_, rfl⟩⟩
  · next cell =>
    obtain ⟨vs, H₁, called, result⟩ := andThen_ok h
    obtain ⟨rfl, _, result⟩ := singleResult_ok result
    exact ⟨.trans (.set cell (.inr (by simp))) (callWith_later ok called), result⟩
  · obtain ⟨later, result⟩ := forceWith_ok ok h
    exact ⟨later, .inr result⟩

theorem select_mem (h : select w i alternatives = some (alternative, fields)) : alternative ∈ alternatives := by
  induction alternatives with
  | nil => simp [select] at h
  | cons first rest ih =>
    simp only [select] at h
    split at h
    · cases h; exact .head _
    · exact .tail _ (ih h)

theorem smaller_rhs {alternatives : List GrinAlt} (member : alternative ∈ alternatives) :
    sizeOf alternative.grinAltRhs < sizeOf alternatives := by
  have := List.sizeOf_lt_of_mem member
  cases alternative
  simp at this ⊢
  omega

theorem exec_later (keeps : P.PrimsKeepNodes) (ok : LevelOK L) : ∀ (e : GrinExpr) {ρ H ws H'},
    exec P L ρ e H = .ok ws H' → Heap.Later H H' := by
  intro e
  induction h : sizeOf e using Nat.strongRecOn generalizing e with
  | _ size ih =>
    intro ρ H ws H' result
    cases e <;> simp only [exec, reduceCtorEq] at result
    case GrinBind xs e body =>
      obtain ⟨vs, H₁, first, second⟩ := andThen_ok result
      split at second
      · exact .trans (ih _ (by simp at h; omega) e rfl first) (ih _ (by simp at h; omega) body rfl second)
      · simp at second
    case GrinCase =>
      repeat' split at result
      all_goals try simp only [reduceCtorEq] at result
      rw [execAlts_select] at result
      split at result
      · next selected =>
        have := smaller_rhs (select_mem selected)
        exact ih _ (by simp at h; omega) _ rfl result
      · simp at result
    all_goals
      repeat' split at result
      all_goals try simp only [reduceCtorEq] at result
      first
        | exact callWith_later ok result
        | exact (evalWith_ok ok result).1
        | (cases result; first | exact .refl _ | exact .append _ _ | exact keeps _ _ _ _ _ ‹_›)

theorem level_ok (keeps : P.PrimsKeepNodes) : ∀ n, LevelOK (level P n)
  | 0 => ⟨fun h => by simp [level] at h, fun h => by simp [level] at h⟩
  | n + 1 => ⟨fun h => exec_later keeps (level_ok keeps n) _ h, fun h => forceWith_ok (level_ok keeps n) h⟩

/-! ## Equal code respects the relation -/

theorem callWith_related (set : Setting P P' Inv) (levels : LevelRel P P' Inv L L')
    (conf : Conf P Inv R H H') (arguments : VRels R ws ws') :
    Related P Inv R (callWith P L f ws H) (callWith P' L' f ws' H') := by
  have code := set.functions f
  unfold callWith
  cases found : P.functions f with
  | none => trivial
  | some function =>
    obtain ⟨parameters, body⟩ := function
    rw [found] at code
    cases found' : P'.functions f with
    | none => simp [found'] at code
    | some function' =>
      obtain ⟨parameters', body'⟩ := function'
      simp only [found', Option.map_some, Option.some.injEq] at code
      subst code
      simp only [← arguments.length]
      split
      · next length => exact levels.run found found' length conf arguments
      · trivial

theorem updateWith_related (set : Setting P P' Inv) (levels : LevelRel P P' Inv L L')
    (conf : Conf P Inv R H H') (r : R a b) (results : VRels R ws ws') :
    Related P Inv R (updateWith L a ws H) (updateWith L' b ws' H') := by
  unfold updateWith
  split
  · next target cell =>
    obtain ⟨c, c', at₁, at₂, rel⟩ := conf.heap.cells a b r
    cases cell.symm.trans at₁
    match ws', results with
    | [.loc target'], results =>
      cases c' <;> simp only [CRel] at rel
      simp only [at₂]
      exact levels.force (conf.sub (.refl _) (conf.heap.set r cell (by simp [Cell.IsNode]) results.1)
        (set.inv conf.inv (.set cell (by simp [Cell.Later])))) r
  · trivial

theorem forceWith_related (set : Setting P P' Inv) (levels : LevelRel P P' Inv L L')
    (conf : Conf P Inv R H H') (r : R a b) : Related P Inv R (forceWith P L a H) (forceWith P' L' b H') := by
  obtain ⟨c, c', at₁, at₂, rel⟩ := conf.heap.cells a b r
  unfold forceWith
  simp only [at₁, at₂]
  cases c <;> cases c' <;> simp only [CRel] at rel <;> try trivial
  · exact ⟨R, .refl _, conf, r, trivial⟩
  · obtain ⟨rfl, fields⟩ := rel
    have later : Heap.Later H (H.set a .blackhole) := .set at₁ (.inr (by simp))
    refine .andThen (callWith_related set levels
      (conf.sub (.refl _) (conf.heap.set r at₁ (by simp [Cell.IsNode]) trivial) (set.inv conf.inv later)) fields) ?_
    exact fun _ _ more conf results => updateWith_related set levels conf (more _ _ r) results
  · exact levels.force conf rel

theorem singleResult_related (conf : Conf P Inv R H H') (results : VRels R ws ws') :
    Related P Inv R (singleResult ws H) (singleResult ws' H') := by
  match ws, ws', results with
  | [], [], _ => trivial
  | [.lit l], [.lit l'], results => exact ⟨R, .refl _, conf, results⟩
  | [.loc a], [.loc b], results =>
    obtain ⟨c, c', at₁, at₂, rel⟩ := conf.heap.cells a b results.1
    simp only [singleResult, at₁, at₂]
    cases c <;> cases c' <;> simp only [CRel] at rel <;> try trivial
    exact ⟨R, .refl _, conf, results⟩
  | _ :: _ :: _, _, _ => simp [singleResult, Related]

theorem evalWith_related (set : Setting P P' Inv) (levels : LevelRel P P' Inv L L')
    (conf : Conf P Inv R H H') (rel : VRel R w w') :
    Related P Inv R (evalWith P L mode w H) (evalWith P' L' mode w' H') := by
  match w, w', rel with
  | .lit l, .lit l', rel => exact ⟨R, .refl _, conf, rel, trivial⟩
  | .loc a, .loc b, r =>
    have forced := forceWith_related set levels conf r
    obtain ⟨c, c', at₁, at₂, rel⟩ := conf.heap.cells a b r
    cases mode with
    | EvalUpdate => simpa only [evalWith] using forced
    | EvalSingleEntry =>
      cases c <;> cases c' <;> simp only [CRel] at rel <;>
        (simp only [evalWith, at₁, at₂]; try exact forced) <;> try trivial
      · obtain ⟨rfl, fields⟩ := rel
        have later : Heap.Later H (H.set a .entered) := .set at₁ (.inr (by simp))
        refine .andThen (callWith_related set levels
          (conf.sub (.refl _) (conf.heap.set r at₁ (by simp [Cell.IsNode]) trivial)
            (set.inv conf.inv later)) fields) ?_
        exact fun _ _ _ conf results => singleResult_related conf results

end Grin
