import Grin.EqualCode
import Grin.Operations

/-!
# The claims that a bind adds

`bindResults` adds claims about the binders of a `GrinBind`. This file proves
that they are true after the value expression gave its result. The proof needs
one precondition: the binders are new names. `forget` removes the claims
about a binder, but it keeps a claim whose node has the binder in a field.

`bindResults` looks at the value expression of the target. The claims are about
the heap of the source. `Learns` is the connection: it tells what the form of
the target says about a result of the source.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {P : Program}

/-! ## New binders -/

/-- The binders are different from each other and from all names in scope. -/
def Fresh (S : Scope) (xs : List GrinVar) : Prop :=
  (xs.map key).Nodup ∧ ∀ x ∈ xs, key x ∉ S

/-- The scope of the body of a bind. -/
def Scope.add (S : Scope) (xs : List GrinVar) : Scope := xs.map key ++ S

theorem ValueIn.mono (h : ValueIn S v) (more : ∀ k ∈ S, k ∈ S') : ValueIn S' v := by
  cases v with
  | GrinVarValue x => exact more _ h
  | _ => trivial

theorem ValueIn.add (h : ValueIn S v) : ValueIn (S.add xs) v :=
  h.mono fun _ => List.mem_append_right _

/-- A bind of new names keeps the value of an operand. -/
theorem value_fresh {ρ : Rho} (fresh : Fresh S xs) (h : ValueIn S v) :
    value P (ρ.bind xs ws) v = value P ρ v := by
  cases v with
  | GrinVarValue x =>
    exact Rho.bind_other fun y member same => fresh.2 y member (by rw [same]; exact h)
  | _ => rfl

theorem values_fresh {ρ : Rho} (fresh : Fresh S xs) (h : ∀ v ∈ vs, ValueIn S v) :
    values P (ρ.bind xs ws) vs = values P ρ vs :=
  values_congr fun v member => value_fresh fresh (h v member)

/-! ## The scope of the claims -/

/-- The operands of an expression that the rules look at are in scope. A node has
fewer fields than `limit`. -/
def OperandsIn (S : Scope) : GrinExpr → Prop
  | .GrinConstant vs => ∀ v ∈ items vs, ValueIn S v
  | .GrinStore n => (∀ v ∈ items (grinNodeFields n), ValueIn S v) ∧ (items (grinNodeFields n)).length < limit
  | .GrinFetch _ v => ValueIn S v
  | _ => True

theorem EnvIn.mono (h : EnvIn env S) (more : ∀ k ∈ S, k ∈ S') : EnvIn env S' where
  knownGood := h.knownGood
  evaluatedIn := h.evaluatedIn.mono more
  pointersGood := h.pointersGood
  pointerVars := h.pointerVars.mono more
  staticsGood := h.staticsGood
  known x n found :=
    let ⟨name, fields, length⟩ := h.known x n found
    ⟨more _ name, fun v member => (fields v member).mono more, length⟩
  pointers k y found :=
    let ⟨name, fields⟩ := h.pointers k y found
    ⟨more _ name, fun x member => more _ (fields x member)⟩
  statics := h.statics

/-- The fields of a known node are in scope. -/
theorem knownNode_in (inside : EnvIn env S) (h : knownAt env v = some n) :
    (∀ w ∈ items (grinNodeFields n), ValueIn S w) ∧ (items (grinNodeFields n)).length < limit := by
  cases v with
  | GrinVarValue x => exact (inside.known x n h).2
  | GrinGlobalValue name =>
    obtain ⟨fields, length⟩ := inside.statics name n h
    exact ⟨fun w member => (fields w member).mono (by simp), length⟩
  | GrinLitValue l => simp [knownAt] at h

/-! ## The truth of the claims -/

theorem Points.same {x y : GrinVar} (h : Points P H ρ (.GrinVarValue x) n) (same : key x = key y) :
    Points P H ρ (.GrinVarValue y) n := by
  obtain ⟨a, ws, pointer, rest⟩ := h
  exact ⟨a, ws, by simpa [value, same] using pointer, rest⟩

theorem Points.pointer (h : Points P H ρ v (pointerNode k)) (same : pointerOrder k k' = .eq) :
    Points P H ρ v (pointerNode k') := by
  obtain ⟨a, ws, pointer, fields, node⟩ := h
  obtain ⟨name, variables⟩ := pointerOrder_eq same
  refine ⟨a, ws, pointer, ?_, by simpa only [pointerNode, grinNodeTag, tagOf, name] using node⟩
  rw [← fields]
  simp only [pointerNode, grinNodeFields, items_haskell]
  have all : ∀ {xs ys : List GrinVar}, xs.map key = ys.map key →
      values P ρ (ys.map .GrinVarValue) = values P ρ (xs.map .GrinVarValue) := by
    intro xs
    induction xs with
    | nil => intro ys h; cases ys <;> simp_all
    | cons x xs ih =>
      intro ys h
      cases ys with
      | nil => simp at h
      | cons y ys =>
        simp only [List.map_cons, List.cons.injEq] at h
        simp [values, value, h.1, ih h.2]
  exact all variables

theorem know_ok (ok : EnvOK P env ρ H) (points : Points P H ρ (.GrinVarValue x) n) (knows : Knows x n env env') : EnvOK P env' ρ H where
  known y m found := by
    rw [knows.known] at found
    split at found
    · next same => cases found; exact points.same same.symm
    · exact ok.known y m found
  evaluated y has := ok.evaluated y (knows.evaluated ▸ has)
  pointers k y found := by
    rcases knows.pointers k y found with found | ⟨k', rfl, rfl, same⟩
    · exact ok.pointers k y found
    · exact points.pointer (eq_symm same)
  statics := by rw [knows.statics]; exact ok.statics

theorem evaluated_ok (ok : EnvOK P env ρ H) (found : ρ (key x) = some w) (whnf : Whnf H w) (evaluates : Evaluates x env env') :
    EnvOK P env' ρ H where
  known := by rw [evaluates.known]; exact ok.known
  evaluated k has := by
    rcases (evaluates.evaluated k).mp has with rfl | has
    · exact ⟨w, found, whnf⟩
    · exact ok.evaluated k has
  pointers := by rw [evaluates.pointers]; exact ok.pointers
  statics := by rw [evaluates.statics]; exact ok.statics

/-- New binders keep each claim. -/
theorem EnvOK.bind (ok : EnvOK P env ρ H) (inside : EnvIn env S) (fresh : Fresh S xs) :
    EnvOK P env (ρ.bind xs ws) H where
  known x n found := by
    obtain ⟨a, vs, pointer, fields, node⟩ := ok.known x n found
    obtain ⟨name, scope, _⟩ := inside.known x n found
    exact ⟨a, vs, (value_fresh (v := .GrinVarValue x) fresh name).trans pointer,
      (values_fresh fresh scope).trans fields, node⟩
  evaluated k has := by
    obtain ⟨w, found, whnf⟩ := ok.evaluated k has
    refine ⟨w, (Rho.bind_other fun y member same => ?_).trans found, whnf⟩
    exact fresh.2 y member (same ▸ inside.evaluatedIn.inside k has)
  pointers k y found := by
    obtain ⟨a, vs, pointer, fields, node⟩ := ok.pointers k y found
    obtain ⟨name, scope⟩ := inside.pointers k y found
    refine ⟨a, vs, (value_fresh (v := .GrinVarValue y) fresh name).trans pointer,
      (values_fresh fresh fun v member => ?_).trans fields, node⟩
    simp only [pointerNode, grinNodeFields, items_haskell] at member
    obtain ⟨x, bound, rfl⟩ := List.mem_map.mp member
    exact scope x bound
  statics := ok.statics

theorem forget_ok (ok : EnvOK P env ρ H) (forgets : Forgets xs env env') : EnvOK P env' ρ H where
  known x n found := by
    rw [forgets.known] at found
    split at found
    · simp at found
    · exact ok.known x n found
  evaluated k has := ok.evaluated k (forgets.evaluated k has)
  pointers k y found := ok.pointers k y (forgets.pointers k y found)
  statics := by rw [forgets.statics]; exact ok.statics

/-! ## The claims of `bindResults` -/

/-- What `bindResults` can add to the environment, one case for each claim.
The proofs below use this relation and not the generated code, so only the
proof of `bindResults_added` depends on the form of the code. -/
inductive Added (env : Env) : List GrinVar → GrinExpr → Env → Prop
  | nothing : Forgets xs env env₁ → Added env xs e env₁
  | store : Forgets [x] env env₁ → Knows x n env₁ env₂ → Added env [x] (.GrinStore n) env₂
  | copyKnown : Forgets [x] env env₁ → knownAt env₁ v = some n → Knows x n env₁ env₂ →
      Added env [x] (.GrinConstant (.«:» v .«[]»)) env₂
  | copyEvaluated : Forgets [x] env env₁ → EvaluatedAt env₁ v → Evaluates x env₁ env₂ →
      Added env [x] (.GrinConstant (.«:» v .«[]»)) env₂
  | eval : Forgets [x] env env₁ → Evaluates x env₁ env₂ → Added env [x] (.GrinEval mode rep v) env₂
  | fetch : Forgets xs env env₁ → Knows pointer (.GrinNode tag (haskell (xs.map .GrinVarValue))) env₁ env₂ →
      Added env xs (.GrinFetch tag (.GrinVarValue pointer)) env₂

theorem key_added {S : Scope} (member : x ∈ xs) : key x ∈ S.add xs :=
  List.mem_append_left _ (List.mem_map_of_mem member)

/-- `bindResults` has a result, and it names only variables in scope. -/
theorem bindResults_added {xs : GHC.Types.«[]» GrinVar} (inside : EnvIn env S) (operands : OperandsIn S e)
    (length : (items xs).length < limit) (space : Space (S.add (items xs))) (room : (envPointers env).count + 1 < limit) :
    ∃ env', bindResults env xs e = some env' ∧ Added env (items xs) e env' ∧ EnvIn env' (S.add (items xs)) ∧
      (envPointers env').count ≤ (envPointers env).count + 1 := by
  obtain ⟨env₁, eq, forgets, inside₁⟩ := forget_spec (xs := xs) (inside.mono fun _ => List.mem_append_right _)
    (fun x member => key_added member) space (by omega)
  have room₁ : (envPointers env₁).count + 1 < limit := Nat.lt_of_le_of_lt (Nat.succ_le_succ forgets.count) room
  have count₁ := forgets.count
  -- The conclusion for one result of the function.
  let Good (result : Option Env) := ∃ env', result = some env' ∧ Added env (items xs) e env' ∧
    EnvIn env' (S.add (items xs)) ∧ (envPointers env').count ≤ (envPointers env).count + 1
  have nothing : ∀ {result}, result = some env₁ → Good result := fun h => ⟨env₁, h, .nothing forgets, inside₁, by omega⟩
  have knowing : ∀ {x n result}, result = know x n env₁ → key x ∈ S.add (items xs) →
      (∀ v ∈ items (grinNodeFields n), ValueIn (S.add (items xs)) v) → (items (grinNodeFields n)).length < limit →
      (∀ {env₂}, Knows x n env₁ env₂ → Added env (items xs) e env₂) → Good result := by
    intro x n result h name fields length added
    obtain ⟨env₂, eq, knows, inside₂⟩ := know_spec inside₁ name fields length space room₁
    have := knows.count
    exact ⟨env₂, h.trans eq, added knows, inside₂, by omega⟩
  have evaluating : ∀ {x result}, result = evaluated x env₁ → key x ∈ S.add (items xs) →
      (∀ {env₂}, Evaluates x env₁ env₂ → Added env (items xs) e env₂) → Good result := by
    intro x result h name added
    obtain ⟨env₂, eq, evaluates, inside₂⟩ := evaluated_spec inside₁ name space
    exact ⟨env₂, h.trans eq, added evaluates, inside₂, by rw [evaluates.pointers]; omega⟩
  change Good (bindResults env xs e)
  generalize whole : bindResults env xs e = result
  unfold bindResults at whole
  extract_lets rebound x_fail at whole
  have force : rebound.force = some env₁ := eq
  -- The last rule: a fetch gives a claim about its pointer.
  have last : Good (x_fail env) := by
    simp only [x_fail]
    clear whole x_fail
    simp only [force, Option.bind_some]
    split
    · split
      · next tag _ pointer =>
        have test : ∀ y ∈ items xs, ((GHC.Classes.«==» GrinVar «$fEqGrinVar») y).bind (fun f => f pointer) =
            some (boolean (decide (key y = key pointer))) := fun y _ => by
          show some («$fEqGrinVar$c==» y pointer) = _
          have := varEq_iff y pointer
          cases h : «$fEqGrinVar$c==» y pointer <;> simp_all [boolean]
        simp only [notElem_eq test, Option.bind_some, map_eq (f := fun a0 => some («$WGrinVarValue» a0)) (g := GrinValue.GrinVarValue) (list := xs) (fun _ _ => rfl)]
        split
        · split
          · refine knowing (n := .GrinNode tag (haskell ((items xs).map .GrinVarValue))) rfl
              (List.mem_append_right _ operands) ?_ (by simpa [grinNodeFields] using length) (.fetch forgets)
            simp only [grinNodeFields, items_haskell, List.mem_map]
            rintro _ ⟨x, member, rfl⟩
            exact key_added member
          · exact nothing rfl
        · exact nothing rfl
      · exact nothing rfl
    · exact nothing rfl
  clear_value x_fail
  subst whole
  split
  · split
    · next x _ =>
      have name : key x ∈ S.add (items (.«:» x .«[]»)) := key_added (.head _)
      split
      · exact knowing (by rw [force]; rfl) name (fun v member => (operands.1 v member).add) operands.2 (.store forgets)
      · split
        · split
          · next v _ =>
            simp only [force, Option.bind_some, knownNode_eq inside₁]
            split
            · next n found =>
              have found : knownAt env₁ v = some n := by
                cases h : knownAt env₁ v <;> simp_all [maybe]
              obtain ⟨fields, length⟩ := knownNode_in inside₁ found
              exact knowing rfl name fields length (.copyKnown forgets found)
            · obtain ⟨answer, eq, reason⟩ := isEvaluated_eq inside₁ v
              simp only [eq, Option.bind_some]
              cases answer with
              | true => exact evaluating rfl name (.copyEvaluated forgets (reason rfl))
              | false => exact last
          · exact last
        · exact last
      · exact evaluating (by rw [force]; rfl) name (.eval forgets)
      · exact last
    · exact last
  · exact last

/-- The base of the environment stays. -/
theorem Added.base (h : Added env xs e env') : SameBase env env' := by
  cases h with
  | nothing f => exact f.base
  | store f k | copyKnown f _ k | fetch f k => exact f.base.trans k.base
  | copyEvaluated f _ k | eval f k => exact f.base.trans k.base

/-! ## What the target says about the source -/

/-- Two pointers at equal nodes. A shared store gives such a pair. -/
def Twin (H : Heap) (w w₀ : Val) : Prop :=
  ∃ a a₀ tag ws, w = .loc a ∧ w₀ = .loc a₀ ∧ H[a]? = some (.node tag ws) ∧ H[a₀]? = some (.node tag ws)

/-- The simplifier has a claim about the node of this value. -/
def Familiar (env : Env) (v : GrinValue) : Prop :=
  (∃ n, knownAt env v = some n) ∨
    ∃ x y k, v = .GrinVarValue x ∧ (envPointers env).get pointerOrder k = some y ∧ key y = key x

/-- What the target expression says about a result of the source expression. -/
def Learns (P : Program) (env : Env) (ρ : Rho) (H : Heap) (ws : List Val) : GrinExpr → Prop
  | .GrinConstant vs => ∃ ws₀, values P ρ (items vs) = some ws₀ ∧
      (ws = ws₀ ∨ ∃ v w w₀, items vs = [v] ∧ ws = [w] ∧ ws₀ = [w₀] ∧ Twin H w w₀ ∧ Familiar env v)
  | .GrinStore n => ∃ a vs, ws = [.loc a] ∧ values P ρ (items (grinNodeFields n)) = some vs ∧ NodeAt H a (tagOf (grinNodeTag n)) vs
  | .GrinEval _ _ _ => ∃ w, ws = [w] ∧ Whnf H w
  | .GrinFetch tag v => ∃ a, value P ρ v = some (.loc a) ∧ NodeAt H a (tagOf tag) ws
  | _ => True

theorem Twin.later (h : Twin H w w₀) (change : Heap.Later H H') : Twin H' w w₀ := by
  obtain ⟨a, a₀, tag, ws, rfl, rfl, cell, cell₀⟩ := h
  obtain ⟨_, at₁, rfl⟩ := change a _ cell
  obtain ⟨_, at₂, rfl⟩ := change a₀ _ cell₀
  exact ⟨a, a₀, tag, ws, rfl, rfl, at₁, at₂⟩

theorem Twin.trans (h : Twin H w w₁) (h' : Twin H w₁ w₂) : Twin H w w₂ := by
  obtain ⟨a, a₁, tag, ws, rfl, rfl, cell, cell₁⟩ := h
  obtain ⟨_, a₂, tag', ws', same, rfl, cell₁', cell₂⟩ := h'
  cases same
  cases cell₁.symm.trans cell₁'
  exact ⟨a, a₂, tag, ws, rfl, rfl, cell, cell₂⟩

theorem Twin.whnf (h : Twin H w w₀) : Whnf H w := by
  obtain ⟨a, a₀, tag, ws, rfl, rfl, cell, _⟩ := h
  exact ⟨tag, ws, cell⟩

theorem Twin.node (h : Twin H (.loc a) (.loc a₀)) (node : NodeAt H a₀ tag ws) : NodeAt H a tag ws := by
  obtain ⟨_, _, tag', ws', same, same', cell, cell₀⟩ := h
  cases same; cases same'
  obtain ⟨c, at₀, stored⟩ := node
  cases cell₀.symm.trans at₀
  exact ⟨_, cell, stored⟩

theorem Learns.later (h : Learns P env ρ H ws e) (change : Heap.Later H H') : Learns P env ρ H' ws e := by
  cases e <;> try trivial
  case GrinConstant =>
    obtain ⟨ws₀, found, same | ⟨v, w, w₀, one, one', one'', twin, familiar⟩⟩ := h
    · exact ⟨ws₀, found, .inl same⟩
    · exact ⟨ws₀, found, .inr ⟨v, w, w₀, one, one', one'', twin.later change, familiar⟩⟩
  case GrinStore => exact let ⟨a, vs, one, fields, node⟩ := h; ⟨a, vs, one, fields, node.later change⟩
  case GrinEval => exact let ⟨w, one, whnf⟩ := h; ⟨w, one, whnf.later change⟩
  case GrinFetch => exact let ⟨a, pointer, node⟩ := h; ⟨a, pointer, node.later change⟩

/-- The claims of `bindResults` are true after the value expression. -/
theorem bindResults_ok (ok : EnvOK P env ρ H) (inside : EnvIn env S) (fresh : Fresh S xs)
    (operands : OperandsIn S e) (learns : Learns P env ρ H ws e) (length : xs.length = ws.length) (added : Added env xs e env') :
    EnvOK P env' (ρ.bind xs ws) H := by
  have forgotten : ∀ {env₁}, Forgets xs env env₁ → EnvOK P env₁ (ρ.bind xs ws) H := forget_ok (ok.bind inside fresh)
  have keep : ∀ {v}, ValueIn S v → value P (ρ.bind xs ws) v = value P ρ v := value_fresh fresh
  -- A copy of a value.
  have copy : ∀ {v}, e = .GrinConstant (.«:» v .«[]») →
      ∃ w w₀, ws = [w] ∧ value P (ρ.bind xs ws) v = some w₀ ∧ (w = w₀ ∨ Twin H w w₀) := by
    rintro v rfl
    obtain ⟨ws₀, found, rest⟩ := learns
    rw [keep (operands v (.head _))]
    simp only [items, values] at found
    split at found
    · next w₀ _ first nil =>
      cases nil; cases found
      rcases rest with rfl | ⟨v', w, w₀', one, rfl, same, twin, _⟩
      · exact ⟨w₀, w₀, rfl, first, .inl rfl⟩
      · cases same; exact ⟨w, w₀, rfl, first, .inr twin⟩
    · simp at found
  cases added with
  | nothing forgets => exact forgotten forgets
  | store forgets knows =>
    -- The binder points at the new cell.
    obtain ⟨a, vs, rfl, fields, node⟩ := learns
    refine know_ok (forgotten forgets) ⟨a, vs, by simp [value, Rho.bind, Rho.set], ?_, node⟩ knows
    rw [values_fresh fresh operands.1]; exact fields
  | copyKnown forgets known knows =>
    obtain ⟨w, w₀, rfl, found, same⟩ := copy rfl
    obtain ⟨a, vs, pointer, fields, node⟩ := knownNode_points (forgotten forgets) known
    rw [found] at pointer
    cases pointer
    rcases same with rfl | twin
    · exact know_ok (forgotten forgets) ⟨a, vs, by simp [value, Rho.bind, Rho.set], fields, node⟩ knows
    · obtain ⟨a', _, _, _, rfl, _⟩ := id twin
      exact know_ok (forgotten forgets) ⟨a', vs, by simp [value, Rho.bind, Rho.set], fields, twin.node node⟩ knows
  | copyEvaluated forgets isEval evaluates =>
    obtain ⟨w, w₀, rfl, found, same⟩ := copy rfl
    obtain ⟨w', found', whnf⟩ := isEval.whnf (forgotten forgets)
    rw [found] at found'
    cases found'
    refine evaluated_ok (w := w) (forgotten forgets) (by simp [Rho.bind, Rho.set]) ?_ evaluates
    rcases same with rfl | twin
    · exact whnf
    · exact twin.whnf
  | eval forgets evaluates =>
    -- The binder is in weak-head normal form.
    obtain ⟨w, rfl, whnf⟩ := learns
    exact evaluated_ok (w := w) (forgotten forgets) (by simp [Rho.bind, Rho.set]) whnf evaluates
  | fetch forgets knows =>
    -- The pointer points at a node with the tag and the results.
    obtain ⟨a, found, node⟩ := learns
    refine know_ok (forgotten forgets) ?_ knows
    refine ⟨a, ws, ?_, ?_, node⟩
    · rw [keep (v := .GrinVarValue _) operands]
      exact found
    · simp only [grinNodeFields, items_haskell]
      exact values_bound fresh.1 length

/-! ## Claims that do not come from a bind -/

theorem Familiar.of_forgets (h : Familiar env₁ v) (forgets : Forgets xs env env₁) : Familiar env v := by
  rcases h with ⟨n, known⟩ | ⟨x, y, k, rfl, found, same⟩
  · refine .inl ⟨n, ?_⟩
    cases v with
    | GrinVarValue x =>
      simp only [knownAt, forgets.known] at known
      split at known
      · simp at known
      · exact known
    | GrinGlobalValue g => simpa only [knownAt, forgets.statics] using known
    | GrinLitValue l => simp [knownAt] at known
  · exact .inr ⟨x, y, k, rfl, forgets.pointers k y found, same⟩

theorem Familiar.of_knows (h : Familiar env₂ v) (knows : Knows x n env₁ env₂) (other : ∀ y, v = .GrinVarValue y → key x ≠ key y) :
    Familiar env₁ v := by
  rcases h with ⟨m, known⟩ | ⟨z, y, k, rfl, found, same⟩
  · refine .inl ⟨m, ?_⟩
    cases v with
    | GrinVarValue y =>
      simp only [knownAt, knows.known, (other y rfl).symm, ite_false] at known
      exact known
    | GrinGlobalValue g => simpa only [knownAt, knows.statics] using known
    | GrinLitValue l => simp [knownAt] at known
  · rcases knows.pointers k y found with found | ⟨_, rfl, _, _⟩
    · exact .inr ⟨z, y, k, rfl, found, same⟩
    · exact absurd same (other z rfl)

theorem Familiar.of_evaluates (h : Familiar env₂ v) (evaluates : Evaluates x env₁ env₂) : Familiar env₁ v := by
  rcases h with ⟨m, known⟩ | ⟨z, y, k, rfl, found, same⟩
  · refine .inl ⟨m, ?_⟩
    cases v <;> simpa only [knownAt, evaluates.known, evaluates.statics] using known
  · exact .inr ⟨z, y, k, rfl, evaluates.pointers ▸ found, same⟩

/-- An operand that has a claim in the body, and that is not a binder, has a
claim before the bind. This is true when the value expression is a store or a
constant. -/
theorem Familiar.outside (h : Familiar env' v) (added : Added env xs e env') (pure : isPureExpression e = .True)
    (other : ∀ x ∈ xs, ∀ y, v = .GrinVarValue y → key x ≠ key y) : Familiar env v := by
  cases added with
  | nothing forgets => exact h.of_forgets forgets
  | store forgets knows => exact (h.of_knows knows (other _ (.head _))).of_forgets forgets
  | copyKnown forgets _ knows => exact (h.of_knows knows (other _ (.head _))).of_forgets forgets
  | copyEvaluated forgets _ evaluates => exact (h.of_evaluates evaluates).of_forgets forgets
  | eval => simp [isPureExpression] at pure
  | fetch => simp [isPureExpression] at pure

/-- When a binder has a claim about its node in the body, the value is a store
or a copy of a value with a claim. -/
theorem Familiar.binder (h : Familiar env' (.GrinVarValue y)) (added : Added env [x] e env') (same : key x = key y)
    (inside : EnvIn env S) (operands : OperandsIn S e) (fresh : Fresh S [x]) :
    (∃ n, e = .GrinStore n) ∨ ∃ v, e = .GrinConstant (.«:» v .«[]») ∧ Familiar env v := by
  have new : key x ∉ S := fresh.2 x (.head _)
  have forgotten : ∀ {env₁}, Forgets [x] env env₁ → ¬Familiar env₁ (.GrinVarValue y) := by
    rintro env₁ forgets (⟨n, known⟩ | ⟨_, z, k, one, found, same'⟩)
    · simp [knownAt, forgets.known, same] at known
    · cases one
      exact new (by rw [same, ← same']; exact (inside.pointers k z (forgets.pointers k z found)).1)
  cases added with
  | nothing forgets => exact absurd h (forgotten forgets)
  | store => exact .inl ⟨_, rfl⟩
  | copyKnown forgets known => exact .inr ⟨_, rfl, Familiar.of_forgets (.inl ⟨_, known⟩) forgets⟩
  | copyEvaluated forgets _ evaluates => exact absurd (h.of_evaluates evaluates) (forgotten forgets)
  | eval forgets evaluates => exact absurd (h.of_evaluates evaluates) (forgotten forgets)
  | @fetch _ _ pointer _ _ forgets knows =>
    refine absurd (h.of_knows knows ?_) (forgotten forgets)
    rintro _ ⟨⟩ apart
    exact new (by rw [same, ← apart]; exact operands)

end Grin
