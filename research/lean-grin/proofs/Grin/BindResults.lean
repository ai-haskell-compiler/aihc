import Grin.EvalRule

/-!
# The claims that a bind adds

`bindResults` adds claims about the binders of a `GrinBind`. This file proves
that they are true after the value expression gave its result. The proof needs
one precondition: the binders are new names. `forget` removes the claims
about a binder, but it keeps a claim whose node has the binder in a field.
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

theorem forget_known (x : GrinVar) :
    (forget xs env).envKnown.lookup x = if ∃ y ∈ xs, key y = key x then none else env.envKnown.lookup x := by
  have : (forget xs env).envKnown = Hs.foldl' (Hs.flip Hs.Map.delete) env.envKnown xs := by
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

theorem ValueIn.add (h : ValueIn S v) : ValueIn (S.add xs) v := by
  cases v with
  | GrinVarValue x => exact List.mem_append_right _ h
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

/-! ## The claims -/

theorem Points.same {x y : GrinVar} (h : Points P H ρ (.GrinVarValue x) n) (same : key x = key y) :
    Points P H ρ (.GrinVarValue y) n := by
  obtain ⟨a, ws, pointer, rest⟩ := h
  exact ⟨a, ws, by simpa [value, same] using pointer, rest⟩

theorem know_ok (ok : EnvOK P env ρ H) (points : Points P H ρ (.GrinVarValue x) n) : EnvOK P (know x n env) ρ H where
  known y m found := by
    rw [know_known, Hs.Map.lookup_insert] at found
    split at found
    · next same => cases found; exact points.same (compare_eq.mp same)
    · exact ok.known y m found
  evaluated y has := ok.evaluated y (know_evaluated ▸ has)
  statics name m found := ok.statics name m (know_statics ▸ found)

theorem evaluated_ok (ok : EnvOK P env ρ H) (found : ρ (key x) = some w) (whnf : Whnf H w) :
    EnvOK P (evaluated x env) ρ H where
  known := ok.known
  evaluated y has := by
    rcases Hs.Set.has_insert.mp has with same | has
    · exact ⟨w, by rw [← compare_eq.mp same]; exact found, whnf⟩
    · exact ok.evaluated y has
  statics := ok.statics

theorem forget_ok (ok : EnvOK P env ρ H) (inside : EnvIn env S) (fresh : Fresh S xs) :
    EnvOK P (forget xs env) (ρ.bind xs ws) H where
  known x n found := by
    rw [forget_known] at found
    split at found
    · simp at found
    · next other =>
      obtain ⟨a, vs, pointer, fields, node⟩ := ok.known x n found
      refine ⟨a, vs, ?_, ?_, node⟩
      · exact (Rho.bind_other fun y member same => other ⟨y, member, same⟩).trans pointer
      · rw [values_fresh fresh (inside.known x n found)]; exact fields
  evaluated x has := by
    obtain ⟨has, other⟩ := (forget_evaluated x).mp has
    rw [Rho.bind_other other]
    exact ok.evaluated x has
  statics name n found := ok.statics name n (forget_statics ▸ found)

/-- The operands of an expression that the rules look at are in scope. -/
def OperandsIn (S : Scope) : GrinExpr → Prop
  | .GrinConstant vs => ∀ v ∈ vs, ValueIn S v
  | .GrinStore n => ∀ v ∈ n.grinNodeFields, ValueIn S v
  | .GrinFetch _ v => ValueIn S v
  | _ => True

theorem ValueIn.mono (h : ValueIn S v) (more : ∀ k ∈ S, k ∈ S') : ValueIn S' v := by
  cases v with
  | GrinVarValue x => exact more _ h
  | _ => trivial

/-- The fields of a known node are in scope. -/
theorem knownNode_in (inside : EnvIn env S) (h : knownNode env v = some n) :
    ∀ w ∈ n.grinNodeFields, ValueIn S w := by
  cases v with
  | GrinVarValue x => exact inside.known x n h
  | GrinGlobalValue name => exact fun w member => (inside.statics name n h w member).mono (by simp)
  | GrinLitValue l => simp [knownNode] at h

theorem know_in (inside : EnvIn env S) (fields : ∀ v ∈ n.grinNodeFields, ValueIn S v) :
    EnvIn (know x n env) S where
  known y m found := by
    rw [know_known, Hs.Map.lookup_insert] at found
    split at found
    · cases found; exact fields
    · exact inside.known y m found
  statics name m found := inside.statics name m (know_statics ▸ found)

theorem evaluated_in (inside : EnvIn env S) : EnvIn (evaluated x env) S := ⟨inside.known, inside.statics⟩

theorem forget_in (inside : EnvIn env S) : EnvIn (forget xs env) (S.add xs) where
  known x n found v member := by
    rw [forget_known] at found
    split at found
    · simp at found
    · exact (inside.known x n found v member).add
  statics name n found := inside.statics name n (forget_statics ▸ found)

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
  simp only []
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

/-- The nodes that `bindResults` adds name only variables in scope. -/
theorem bindResults_in (inside : EnvIn env S) (operands : OperandsIn S e) :
    EnvIn (bindResults env xs e) (S.add xs) := by
  have forgotten : ∀ {xs}, EnvIn (forget xs env) (S.add xs) := forget_in inside
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added
  cases added with
  | nothing => exact forgotten
  | store => exact know_in forgotten fun v member => (operands v member).add
  | copyKnown known => exact know_in forgotten (knownNode_in forgotten known)
  | copyEvaluated => exact evaluated_in forgotten
  | eval => exact evaluated_in forgotten
  | fetch =>
    refine know_in forgotten ?_
    intro v member
    obtain ⟨x, bound, rfl⟩ := List.mem_map.mp member
    exact List.mem_append_left _ (List.mem_map_of_mem bound)

theorem runs_constant (h : Runs P ρ (.GrinConstant vs) H ws H') : values P ρ vs = some ws ∧ H' = H := by
  cases h with
  | step first rest =>
    cases first with
    | constant found =>
      cases rest with
      | refl => exact ⟨found, rfl⟩
      | step first _ => cases first

theorem runs_store (h : Runs P ρ (.GrinStore n) H ws H') :
    ∃ vs, values P ρ n.grinNodeFields = some vs ∧ ws = [.loc H.length] ∧
      H' = H ++ [storedCell n.grinNodeTag vs] := by
  cases h with
  | step first rest =>
    cases first with
    | store found =>
      cases rest with
      | refl => exact ⟨_, found, rfl, rfl⟩
      | step first _ => cases first

theorem runs_fetch (h : Runs P ρ (.GrinFetch tag v) H ws H') :
    ∃ a, value P ρ v = some (.loc a) ∧ H[a]? = some (storedCell tag ws) ∧ H' = H := by
  cases h with
  | step first rest =>
    cases first with
    | fetch pointer cell =>
      cases rest with
      | refl => exact ⟨_, pointer, cell, rfl⟩
      | step first _ => cases first

/-- The claims of `bindResults` are true after the value expression. -/
theorem bindResults_ok (prims : P.PrimsKeepNodes) (ok : EnvOK P env ρ H) (inside : EnvIn env S)
    (fresh : Fresh S xs) (operands : OperandsIn S e) (run : Runs P ρ e H ws H') (length : xs.length = ws.length) :
    EnvOK P (bindResults env xs e) (ρ.bind xs ws) H' := by
  have forgotten : EnvOK P (forget xs env) (ρ.bind xs ws) H' :=
    forget_ok (ok.later (run.later prims)) inside fresh
  have keep : ∀ {v}, ValueIn S v → value P (ρ.bind xs ws) v = value P ρ v := value_fresh fresh
  -- A copy of a value.
  have copy : ∀ {v}, e = .GrinConstant [v] →
      ∃ w, ws = [w] ∧ value P (ρ.bind xs ws) v = some w := by
    rintro v rfl
    obtain ⟨found, rfl⟩ := runs_constant run
    rw [keep (operands v (.head _))]
    simp only [values] at found
    split at found
    · next w _ first rest => cases rest; exact ⟨w, by simpa using found.symm, first⟩
    · simp at found
  have added := bindResults_added (env := env) (xs := xs) (e := e)
  generalize bindResults env xs e = env' at added
  cases added with
  | nothing => exact forgotten
  | store =>
    -- The binder points at the new cell.
    obtain ⟨vs, fields, rfl, rfl⟩ := runs_store run
    refine know_ok forgotten ⟨H.length, vs, by simp [value, Rho.bind, Rho.set], ?_, _, ?_, .refl _⟩
    · rw [values_fresh fresh operands]; exact fields
    · simp
  | copyKnown known =>
    obtain ⟨w, rfl, found⟩ := copy rfl
    obtain ⟨a, vs, pointer, rest⟩ := knownNode_points forgotten known
    rw [found] at pointer
    cases pointer
    exact know_ok forgotten ⟨a, vs, by simp [value, Rho.bind, Rho.set], rest⟩
  | copyEvaluated isEval =>
    obtain ⟨w, rfl, found⟩ := copy rfl
    obtain ⟨w', found', whnf⟩ := isEvaluated_whnf forgotten isEval
    rw [found] at found'
    cases found'
    exact evaluated_ok forgotten (by simp [Rho.bind, Rho.set]) whnf
  | eval =>
    -- The binder is in weak-head normal form.
    obtain ⟨w, rfl, whnf⟩ := eval_result run
    exact evaluated_ok (w := w) forgotten (by simp [Rho.bind, Rho.set]) whnf
  | fetch =>
    -- The pointer points at a node with the tag and the results.
    obtain ⟨a, found, cell, rfl⟩ := runs_fetch run
    refine know_ok forgotten ⟨a, ws, ?_, values_bound fresh.1 length, _, cell, .refl _⟩
    rw [keep (v := .GrinVarValue _) operands]
    exact found

end Grin
