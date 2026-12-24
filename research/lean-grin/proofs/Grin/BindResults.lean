import Grin.EqualCode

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

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

variable {P : Program}

/-! ## The generated functions on an `Env` -/

theorem know_known : (know x n env).envKnown = Hs.Map.insert x n env.envKnown := by
  simp only [know]
  repeat' split
  all_goals rfl

theorem know_evaluated : (know x n env).envEvaluated = env.envEvaluated := by
  simp only [know]
  repeat' split
  all_goals rfl

theorem know_statics : (know x n env).envStatics = env.envStatics := by
  simp only [know]
  repeat' split
  all_goals rfl

theorem pointerKey_node (h : pointerKey n = some k) : n = pointerNode k := by
  have all : ∀ {vs : List GrinValue} {xs}, GHC.Internal.Traversable.traverse pointerKey_fieldVar vs = some xs →
      vs = xs.map .GrinVarValue := by
    intro vs
    induction vs with
    | nil => intro xs h; simp [Hs.traverse_eq] at h; simp [h]
    | cons v vs ih =>
      intro xs h
      simp only [Hs.traverse_eq, List.mapM_cons, Option.pure_def, Option.bind_eq_bind,
        Option.bind_eq_some_iff, Option.some.injEq] at h ih
      obtain ⟨x, first, ys, rest, rfl⟩ := h
      cases v <;> simp [pointerKey_fieldVar] at first
      subst first
      simp [ih rest]
  unfold pointerKey at h
  split at h
  · next name fields =>
    simp only [Functor.map, Option.map_eq_some_iff] at h
    obtain ⟨xs, fields, rfl⟩ := h
    exact congrArg (GrinNode.mk _) (all fields)
  · simp at h

theorem know_pointers (h : (know x n env).envPointers.lookup k = some y) :
    env.envPointers.lookup k = some y ∨
      ∃ k', y = x ∧ n = pointerNode k' ∧ compare k' k = .eq := by
  simp only [know] at h
  split at h
  · next k' found =>
    split at h
    · simp only [Hs.Map.lookup_insert] at h
      split at h
      · next same => cases h; exact .inr ⟨k', rfl, pointerKey_node found, same⟩
      · exact .inl h
    · exact .inl h
  · exact .inl h

theorem forget_known (x : GrinVar) :
    (forget xs env).envKnown.lookup x = if ∃ y ∈ xs, key y = key x then none else env.envKnown.lookup x := by
  have : (forget xs env).envKnown = GHC.Internal.Foldable.foldl' (GHC.Internal.Base.flip Hs.Map.delete) env.envKnown xs := by
    simp only [forget]
    repeat' split
    all_goals rfl
  simp only [this, Hs.Map.lookup_delete_all, compare_eq]

theorem forget_evaluated (x : GrinVar) :
    (forget xs env).envEvaluated.Has x ↔ env.envEvaluated.Has x ∧ ∀ y ∈ xs, key y ≠ key x := by
  have : (forget xs env).envEvaluated = Hs.Set.difference env.envEvaluated (Hs.Set.fromList xs) := by
    simp only [forget]
    repeat' split
    all_goals rfl
  simp [this, compare_eq]

theorem forget_pointers (h : (forget xs env).envPointers.lookup k = some y) :
    env.envPointers.lookup k = some y := by
  simp only [forget] at h
  split at h
  · exact h
  · exact Hs.Map.lookup_filterWithKey h

theorem forget_statics : (forget xs env).envStatics = env.envStatics := by
  simp only [forget]
  repeat' split
  all_goals rfl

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

theorem ValueIn.inside (h : ValueIn S v) (has : (freeValueVars v).Has x) : key x ∈ S := by
  obtain ⟨y, rfl, same⟩ := has_freeValueVars.mp has
  exact same ▸ h

theorem ValueIn.of_inside (h : ∀ x, (freeValueVars v).Has x → key x ∈ S) : ValueIn S v := by
  cases v with
  | GrinVarValue x => exact h x (has_freeValueVars.mpr ⟨x, rfl, rfl⟩)
  | _ => trivial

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

/-- The operands of an expression that the rules look at are in scope. -/
def OperandsIn (S : Scope) : GrinExpr → Prop
  | .GrinConstant vs => ∀ v ∈ vs, ValueIn S v
  | .GrinStore n => ∀ v ∈ n.grinNodeFields, ValueIn S v
  | .GrinFetch _ v => ValueIn S v
  | _ => True

theorem EnvIn.mono (h : EnvIn env S) (more : ∀ k ∈ S, k ∈ S') : EnvIn env S' where
  known x n found :=
    let ⟨name, fields⟩ := h.known x n found
    ⟨more _ name, fun v member => (fields v member).mono more⟩
  evaluated x has := more _ (h.evaluated x has)
  pointers k y found :=
    let ⟨name, fields⟩ := h.pointers k y found
    ⟨more _ name, fun x member => more _ (fields x member)⟩
  statics := h.statics

/-- The fields of a known node are in scope. -/
theorem knownNode_in (inside : EnvIn env S) (h : knownNode env v = some n) :
    ∀ w ∈ n.grinNodeFields, ValueIn S w := by
  cases v with
  | GrinVarValue x => exact (inside.known x n h).2
  | GrinGlobalValue name => exact fun w member => (inside.statics name n h w member).mono (by simp)
  | GrinLitValue l => simp [knownNode] at h

/-- Two equal keys have the same constructor and the same variables. -/
theorem compare_pointer {k k' : Hs.Text × List GrinVar} (h : compare k k' = .eq) :
    k.1 = k'.1 ∧ k.2.map key = k'.2.map key := by
  change (compareLex (compareOn Prod.fst) (compareOn Prod.snd)) k k' = .eq at h
  simp only [compareLex, compareOn, Ordering.then_eq_eq, Std.compare_eq_iff_eq] at h
  refine ⟨h.1, ?_⟩
  obtain ⟨_, xs⟩ := k
  obtain ⟨_, ys⟩ := k'
  have := h.2
  simp only at this ⊢
  clear h
  induction xs generalizing ys with
  | nil => cases ys <;> simp_all
  | cons x xs ih =>
    cases ys with
    | nil => simp at this
    | cons y ys =>
      simp only [List.compare_cons_cons, Ordering.then_eq_eq, compare_eq] at this
      simp [this.1, ih _ this.2]

theorem know_in (inside : EnvIn env S) (name : key x ∈ S) (fields : ∀ v ∈ n.grinNodeFields, ValueIn S v) :
    EnvIn (know x n env) S where
  known y m found := by
    rw [know_known, Hs.Map.lookup_insert] at found
    split at found
    · next same => cases found; exact ⟨compare_eq.mp same ▸ name, fields⟩
    · exact inside.known y m found
  evaluated y has := inside.evaluated y (know_evaluated ▸ has)
  pointers k y found := by
    rcases know_pointers found with found | ⟨k', rfl, rfl, same⟩
    · exact inside.pointers k y found
    · refine ⟨name, fun z member => ?_⟩
      have member : key z ∈ k.2.map key := List.mem_map_of_mem member
      rw [← (compare_pointer same).2] at member
      obtain ⟨z', member, same⟩ := List.mem_map.mp member
      exact same ▸ fields (.GrinVarValue z') (List.mem_map_of_mem member)
  statics name m found := inside.statics name m (know_statics ▸ found)

theorem evaluated_in (inside : EnvIn env S) (name : key x ∈ S) : EnvIn (evaluated x env) S where
  known := inside.known
  evaluated y has := by
    rcases Hs.Set.has_insert.mp has with same | has
    · exact compare_eq.mp same ▸ name
    · exact inside.evaluated y has
  pointers := inside.pointers
  statics := inside.statics

theorem forget_in (inside : EnvIn env S) : EnvIn (forget xs env) S where
  known x n found := by
    rw [forget_known] at found
    split at found
    · simp at found
    · exact inside.known x n found
  evaluated x has := inside.evaluated x ((forget_evaluated x).mp has).1
  pointers k y found := inside.pointers k y (forget_pointers found)
  statics name n found := inside.statics name n (forget_statics ▸ found)

/-! ## The truth of the claims -/

theorem Points.same {x y : GrinVar} (h : Points P H ρ (.GrinVarValue x) n) (same : key x = key y) :
    Points P H ρ (.GrinVarValue y) n := by
  obtain ⟨a, ws, pointer, rest⟩ := h
  exact ⟨a, ws, by simpa [value, same] using pointer, rest⟩

theorem Points.pointer (h : Points P H ρ v (pointerNode k)) (same : compare k k' = .eq) :
    Points P H ρ v (pointerNode k') := by
  obtain ⟨a, ws, pointer, fields, node⟩ := h
  obtain ⟨name, variables⟩ := compare_pointer same
  refine ⟨a, ws, pointer, ?_, by simpa only [pointerNode, name] using node⟩
  rw [← fields]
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

theorem know_ok (ok : EnvOK P env ρ H) (points : Points P H ρ (.GrinVarValue x) n) : EnvOK P (know x n env) ρ H where
  known y m found := by
    rw [know_known, Hs.Map.lookup_insert] at found
    split at found
    · next same => cases found; exact points.same (compare_eq.mp same)
    · exact ok.known y m found
  evaluated y has := ok.evaluated y (know_evaluated ▸ has)
  pointers k y found := by
    rcases know_pointers found with found | ⟨k', rfl, rfl, same⟩
    · exact ok.pointers k y found
    · exact points.pointer same
  statics := by rw [know_statics]; exact ok.statics

theorem evaluated_ok (ok : EnvOK P env ρ H) (found : ρ (key x) = some w) (whnf : Whnf H w) :
    EnvOK P (evaluated x env) ρ H where
  known := ok.known
  evaluated y has := by
    rcases Hs.Set.has_insert.mp has with same | has
    · exact ⟨w, by rw [← compare_eq.mp same]; exact found, whnf⟩
    · exact ok.evaluated y has
  pointers := ok.pointers
  statics := ok.statics

/-- New binders keep each claim. -/
theorem EnvOK.bind (ok : EnvOK P env ρ H) (inside : EnvIn env S) (fresh : Fresh S xs) :
    EnvOK P env (ρ.bind xs ws) H where
  known x n found := by
    obtain ⟨a, vs, pointer, fields, node⟩ := ok.known x n found
    obtain ⟨name, scope⟩ := inside.known x n found
    exact ⟨a, vs, (value_fresh (v := .GrinVarValue x) fresh name).trans pointer,
      (values_fresh fresh scope).trans fields, node⟩
  evaluated x has := by
    obtain ⟨w, found, whnf⟩ := ok.evaluated x has
    exact ⟨w, (value_fresh (P := P) (v := .GrinVarValue x) fresh (inside.evaluated x has)).trans found, whnf⟩
  pointers k y found := by
    obtain ⟨a, vs, pointer, fields, node⟩ := ok.pointers k y found
    obtain ⟨name, scope⟩ := inside.pointers k y found
    refine ⟨a, vs, (value_fresh (v := .GrinVarValue y) fresh name).trans pointer,
      (values_fresh fresh fun v member => ?_).trans fields, node⟩
    obtain ⟨x, bound, rfl⟩ := List.mem_map.mp member
    exact scope x bound
  statics := ok.statics

theorem forget_ok (ok : EnvOK P env ρ H) : EnvOK P (forget xs env) ρ H where
  known x n found := by
    rw [forget_known] at found
    split at found
    · simp at found
    · exact ok.known x n found
  evaluated x has := ok.evaluated x ((forget_evaluated x).mp has).1
  pointers k y found := ok.pointers k y (forget_pointers found)
  statics := by rw [forget_statics]; exact ok.statics

/-! ## The claims of `bindResults` -/

/-- What `bindResults` can add to the environment, one case for each claim.
The proofs below use this relation and not the generated code, so only the
proof of `bindResults_added` depends on the form of the code. -/
inductive Added (env : Env) : List GrinVar → GrinExpr → Env → Prop
  | nothing : Added env xs e (forget xs env)
  | store : Added env [x] (.GrinStore n) (know x n (forget [x] env))
  | copyKnown : knownNode (forget [x] env) v = some n →
      Added env [x] (.GrinConstant [v]) (know x n (forget [x] env))
  | copyEvaluated : isEvaluated (forget [x] env) v = true →
      Added env [x] (.GrinConstant [v]) (evaluated x (forget [x] env))
  | eval : Added env [x] (.GrinEval mode rep v) (evaluated x (forget [x] env))
  | fetch : Added env xs (.GrinFetch tag (.GrinVarValue pointer))
      (know pointer ⟨tag, xs.map .GrinVarValue⟩ (forget xs env))

theorem bindResults_added : Added env xs e (bindResults env xs e) := by
  unfold bindResults
  simp only [Hs.map_eq]
  repeat' split
  all_goals try simp only [reduceCtorEq] at *
  all_goals try simp only [List.cons.injEq, and_true] at *
  all_goals try subst_vars
  all_goals first
    | exact .store
    | exact .copyKnown ‹_›
    | exact .copyEvaluated ‹_›
    | exact .eval
    | exact .fetch
    | exact .nothing

theorem key_added {S : Scope} (member : x ∈ xs) : key x ∈ S.add xs :=
  List.mem_append_left _ (List.mem_map_of_mem member)

/-- The nodes that `bindResults` adds name only variables in scope. -/
theorem bindResults_in (inside : EnvIn env S) (operands : OperandsIn S e) :
    EnvIn (bindResults env xs e) (S.add xs) := by
  have forgotten : ∀ {xs}, EnvIn (forget xs env) (S.add xs) :=
    (forget_in inside).mono fun _ => List.mem_append_right _
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added
  cases added with
  | nothing => exact forgotten
  | store => exact know_in forgotten (key_added (.head _)) fun v member => (operands v member).add
  | copyKnown known => exact know_in forgotten (key_added (.head _)) (knownNode_in forgotten known)
  | copyEvaluated => exact evaluated_in forgotten (key_added (.head _))
  | eval => exact evaluated_in forgotten (key_added (.head _))
  | fetch =>
    refine know_in forgotten (List.mem_append_right _ operands) ?_
    intro v member
    obtain ⟨x, bound, rfl⟩ := List.mem_map.mp member
    exact key_added bound

/-! ## What the target says about the source -/

/-- Two pointers at equal nodes. A shared store gives such a pair. -/
def Twin (H : Heap) (w w₀ : Val) : Prop :=
  ∃ a a₀ tag ws, w = .loc a ∧ w₀ = .loc a₀ ∧ H[a]? = some (.node tag ws) ∧ H[a₀]? = some (.node tag ws)

/-- The simplifier has a claim about the node of this value. -/
def Familiar (env : Env) (v : GrinValue) : Prop :=
  (∃ n, knownNode env v = some n) ∨
    ∃ x y k, v = .GrinVarValue x ∧ env.envPointers.lookup k = some y ∧ key y = key x

/-- What the target expression says about a result of the source expression. -/
def Learns (P : Program) (env : Env) (ρ : Rho) (H : Heap) (ws : List Val) : GrinExpr → Prop
  | .GrinConstant vs => ∃ ws₀, values P ρ vs = some ws₀ ∧
      (ws = ws₀ ∨ ∃ v w w₀, vs = [v] ∧ ws = [w] ∧ ws₀ = [w₀] ∧ Twin H w w₀ ∧ Familiar env v)
  | .GrinStore n => ∃ a vs, ws = [.loc a] ∧ values P ρ n.grinNodeFields = some vs ∧ NodeAt H a n.grinNodeTag vs
  | .GrinEval _ _ _ => ∃ w, ws = [w] ∧ Whnf H w
  | .GrinFetch tag v => ∃ a, value P ρ v = some (.loc a) ∧ NodeAt H a tag ws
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
    (operands : OperandsIn S e) (learns : Learns P env ρ H ws e) (length : xs.length = ws.length) :
    EnvOK P (bindResults env xs e) (ρ.bind xs ws) H := by
  have forgotten : EnvOK P (forget xs env) (ρ.bind xs ws) H := forget_ok (ok.bind inside fresh)
  have keep : ∀ {v}, ValueIn S v → value P (ρ.bind xs ws) v = value P ρ v := value_fresh fresh
  -- A copy of a value.
  have copy : ∀ {v}, e = .GrinConstant [v] →
      ∃ w w₀, ws = [w] ∧ value P (ρ.bind xs ws) v = some w₀ ∧ (w = w₀ ∨ Twin H w w₀) := by
    rintro v rfl
    obtain ⟨ws₀, found, rest⟩ := learns
    rw [keep (operands v (.head _))]
    simp only [values] at found
    split at found
    · next w₀ _ first nil =>
      cases nil; cases found
      rcases rest with rfl | ⟨v', w, w₀', one, rfl, same, twin, _⟩
      · exact ⟨w₀, w₀, rfl, first, .inl rfl⟩
      · cases same; exact ⟨w, w₀, rfl, first, .inr twin⟩
    · simp at found
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added
  cases added with
  | nothing => exact forgotten
  | store =>
    -- The binder points at the new cell.
    obtain ⟨a, vs, rfl, fields, node⟩ := learns
    refine know_ok forgotten ⟨a, vs, by simp [value, Rho.bind, Rho.set], ?_, node⟩
    rw [values_fresh fresh operands]; exact fields
  | copyKnown known =>
    obtain ⟨w, w₀, rfl, found, same⟩ := copy rfl
    obtain ⟨a, vs, pointer, fields, node⟩ := knownNode_points forgotten known
    rw [found] at pointer
    cases pointer
    rcases same with rfl | twin
    · exact know_ok forgotten ⟨a, vs, by simp [value, Rho.bind, Rho.set], fields, node⟩
    · obtain ⟨a', _, _, _, rfl, _⟩ := id twin
      exact know_ok forgotten ⟨a', vs, by simp [value, Rho.bind, Rho.set], fields, twin.node node⟩
  | copyEvaluated isEval =>
    obtain ⟨w, w₀, rfl, found, same⟩ := copy rfl
    obtain ⟨w', found', whnf⟩ := isEvaluated_whnf forgotten isEval
    rw [found] at found'
    cases found'
    refine evaluated_ok (w := w) forgotten (by simp [Rho.bind, Rho.set]) ?_
    rcases same with rfl | twin
    · exact whnf
    · exact twin.whnf
  | eval =>
    -- The binder is in weak-head normal form.
    obtain ⟨w, rfl, whnf⟩ := learns
    exact evaluated_ok (w := w) forgotten (by simp [Rho.bind, Rho.set]) whnf
  | fetch =>
    -- The pointer points at a node with the tag and the results.
    obtain ⟨a, found, node⟩ := learns
    refine know_ok forgotten ⟨a, ws, ?_, values_bound fresh.1 length, node⟩
    rw [keep (v := .GrinVarValue _) operands]
    exact found

/-! ## Claims that do not come from a bind -/

/-- An operand that has a claim in the body, and that is not a binder, has a
claim before the bind. This is true when the value expression is a store or a
constant. -/
theorem Familiar.outside (h : Familiar (bindResults env xs e) v) (pure : isPureExpression e = true)
    (other : ∀ x ∈ xs, ∀ y, v = .GrinVarValue y → key x ≠ key y) : Familiar env v := by
  have forgotten : ∀ {xs}, Familiar (forget xs env) v → Familiar env v := by
    rintro xs (⟨n, known⟩ | ⟨x, y, k, rfl, found, same⟩)
    · refine .inl ⟨n, ?_⟩
      cases v with
      | GrinVarValue x =>
        simp only [knownNode, forget_known] at known
        split at known
        · simp at known
        · exact known
      | GrinGlobalValue g => simpa only [knownNode, forget_statics] using known
      | GrinLitValue l => simp [knownNode] at known
    · exact .inr ⟨x, y, k, rfl, forget_pointers found, same⟩
  have knows : ∀ {x n xs}, (∀ y, v = .GrinVarValue y → key x ≠ key y) →
      Familiar (know x n (forget xs env)) v → Familiar env v := by
    rintro x n xs other (⟨m, known⟩ | ⟨z, y, k, rfl, found, same⟩)
    · refine forgotten (xs := xs) (.inl ⟨m, ?_⟩)
      cases v with
      | GrinVarValue y =>
        simp only [knownNode, know_known, Hs.Map.lookup_insert, compare_eq, other y rfl, ite_false] at known
        exact known
      | GrinGlobalValue g => simpa only [knownNode, know_statics] using known
      | GrinLitValue l => simp [knownNode] at known
    · rcases know_pointers found with found | ⟨_, rfl, _, _⟩
      · exact forgotten (.inr ⟨z, y, k, rfl, found, same⟩)
      · exact absurd same (other z rfl)
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added h
  cases added with
  | nothing => exact forgotten h
  | store => exact knows (other _ (.head _)) h
  | copyKnown => exact knows (other _ (.head _)) h
  | copyEvaluated => exact forgotten h
  | eval => simp [isPureExpression] at pure
  | fetch => simp [isPureExpression] at pure

/-- When a binder has a claim about its node in the body, the value is a store
or a copy of a value with a claim. -/
theorem Familiar.binder (h : Familiar (bindResults env [x] e) (.GrinVarValue y)) (same : key x = key y)
    (inside : EnvIn env S) (operands : OperandsIn S e) (fresh : Fresh S [x]) :
    (∃ n, e = .GrinStore n) ∨ ∃ v, e = .GrinConstant [v] ∧ Familiar env v := by
  have new : key x ∉ S := fresh.2 x (.head _)
  have forgotten : ¬Familiar (forget [x] env) (.GrinVarValue y) := by
    rintro (⟨n, known⟩ | ⟨_, z, k, one, found, same'⟩)
    · simp [knownNode, forget_known, same] at known
    · cases one
      exact new (by rw [same, ← same']; exact (inside.pointers k z (forget_pointers found)).1)
  have added := bindResults_added (env := env) (xs := [x]) (e := e)
  generalize bindResults env [x] e = env' at added h
  cases added with
  | nothing => exact absurd h forgotten
  | store => exact .inl ⟨_, rfl⟩
  | @copyKnown _ v n known =>
    refine .inr ⟨v, rfl, .inl ⟨n, ?_⟩⟩
    cases v with
    | GrinVarValue z =>
      simp only [knownNode, forget_known] at known
      split at known
      · simp at known
      · exact known
    | GrinGlobalValue g => simpa only [knownNode, forget_statics] using known
    | GrinLitValue l => simp [knownNode] at known
  | copyEvaluated => exact absurd h forgotten
  | eval => exact absurd h forgotten
  | @fetch tag _ pointer =>
    have apart : key pointer ≠ key y := fun e => new (by rw [same, ← e]; exact operands)
    refine absurd ?_ forgotten
    rcases h with ⟨n, known⟩ | ⟨_, z, k, one, found, same'⟩
    · simp only [knownNode, know_known, Hs.Map.lookup_insert, compare_eq, apart, ite_false] at known
      exact .inl ⟨n, known⟩
    · cases one
      rcases know_pointers found with found | ⟨_, rfl, _, _⟩
      · exact .inr ⟨_, z, k, rfl, found, same'⟩
      · exact absurd same' apart

end Grin
