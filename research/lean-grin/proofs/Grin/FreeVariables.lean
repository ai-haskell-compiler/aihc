import Grin.Fragment

/-!
# The free variables of an expression

For code in the class, `freeExprVars` has a result. The variables of the
result are in scope. The proofs need no more than this: the simplifier uses
this function only in a test, and for atomic expressions.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

/-- The limit for the scope, the pointers, and the weight of the code. -/
def space : Nat := 2 ^ 58

theorem space_scope {S : Scope} (h : S.length + n < space) : Space S := by
  simp only [Space, limit, space] at *; omega

theorem space_limit (h : n < space) : n < limit := by
  simp only [limit, space] at *; omega

theorem Scope.length_add {S : Scope} : (S.add xs).length = xs.length + S.length := by
  simp only [Scope.add, List.length_append, List.length_map]

/-- Remove the binders from the free variables of a body. -/
theorem SetIn.without {xs : GHC.Types.«[]» GrinVar} (h : SetIn (S.add (items xs)) fv) (small : Space (S.add (items xs))) :
    ∃ bound u, Data.Set.Internal.fromList GrinVar «$fOrdGrinVar» xs = some bound ∧
      Data.Set.Internal.difference GrinVar «$fOrdGrinVar» fv bound = some u ∧ SetIn S u ∧
      ∀ k, In u k ↔ In fv k ∧ ∀ x ∈ items xs, key x ≠ k := by
  obtain ⟨bound, eq, good, has⟩ := setIn_fromList (list := xs) (fun x member => key_added member) small
  obtain ⟨u, eq', good', has'⟩ := h.difference good.good small
  have all : ∀ k, In u k ↔ In fv k ∧ ∀ x ∈ items xs, key x ≠ k := fun k => by
    rw [has', has]
    simp only [not_exists, not_and, ne_eq]
  refine ⟨bound, u, eq, eq', ⟨good'.good, fun k inside => ?_⟩, all⟩
  obtain ⟨inside, other⟩ := (all k).mp inside
  rcases List.mem_append.mp (h.inside k inside) with member | member
  · obtain ⟨x, member, same⟩ := List.mem_map.mp member
    exact absurd same (other x member)
  · exact member

/-- The atomic expressions that the simplifier can keep. -/
inductive Atom (E : Env) (S : Scope) : GrinExpr → Prop
  | constant : (∀ v ∈ items vs, ValueIn S v) → Atom E S (.GrinConstant vs)
  | store : (∀ v ∈ items (grinNodeFields n), ValueIn S v) → (items (grinNodeFields n)).length < limit → Atom E S (.GrinStore n)
  | eval : ValueIn S v → Atom E S (.GrinEval .EvalUpdate rep v)
  | fetch : ValueIn S v → Atom E S (.GrinFetch tag v)
  | call : direct E f = true → (∀ v ∈ items vs, ValueIn S v) → Atom E S (.GrinCall rep f vs)
  | prim : (∀ v ∈ items vs, ValueIn S v) → Atom E S (.GrinPrimitiveCall rep name vs)

/-- The function gives the operands of an atomic expression. -/
theorem Atom.free (h : Atom E S e) (small : Space S) :
    ∃ fv, freeExprVars e = some fv ∧ SetIn S fv ∧ ∀ k, In fv k ↔ Occurs (operands e) k := by
  rw [freeExprVars.eq_def]
  cases h with
  | constant h | store h | call _ h | prim h => exact freeValues h small
  | eval h | fetch h => exact ⟨_, rfl, freeValue h⟩

/-- For code in the class, the function has a result. -/
theorem free_exists : ∀ {e S}, inFragment E S e = true → S.length + weight e < space →
    ∃ fv, freeExprVars e = some fv ∧ SetIn S fv := by
  intro e
  induction h : weight e using Nat.strongRecOn generalizing e with
  | _ size ih =>
  intro S inside room
  have small := space_scope room
  have simple : Atom E S e → ∃ fv, freeExprVars e = some fv ∧ SetIn S fv := fun kept =>
    let ⟨fv, eq, good, _⟩ := kept.free small; ⟨fv, eq, good⟩
  unfold inFragment at inside
  split at inside <;> simp only [Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq, reduceCtorEq] at inside
  · exact simple (.constant inside)
  · exact simple (.prim inside)
  · exact simple (.store inside (space_limit (by simp only [weight] at h; omega)))
  · exact simple (.eval inside)
  · exact simple (.fetch inside)
  · exact simple (.call inside.1 inside.2)
  · next xs e body =>
    simp only [weight] at h
    have length := Scope.length_add (S := S) (xs := items xs)
    obtain ⟨fv₁, eq₁, good₁⟩ := ih _ (by omega) rfl inside.1.1.1 (by omega)
    obtain ⟨fv₂, eq₂, good₂⟩ := ih _ (by omega) rfl inside.1.2 (by omega)
    obtain ⟨bound, u, eq₃, eq₄, good₃, _⟩ := good₂.without (space_scope (n := weight body) (by omega))
    obtain ⟨fv, eq₅, good, _⟩ := good₁.union good₃ small
    rw [freeExprVars.eq_def]
    exact ⟨fv, bind_eq eq₁ (bind_eq (bind_eq eq₂ (bind_eq eq₃ eq₄)) eq₅), good⟩
  · next v binder alternatives =>
    simp only [altsInFragment_iff, weight] at inside h
    have length := Scope.length_add (S := S) (xs := [binder])
    simp only [List.length_singleton] at length
    have each : ∀ alternative ∈ items alternatives, ∃ fv, freeAlternativeVars binder alternative = some fv ∧ SetIn S fv := by
      intro alternative member
      have less := altWeight_le member
      have length' := Scope.length_add (S := S.add [binder]) (xs := items (grinAltBinders alternative))
      obtain ⟨fv, eq, good⟩ := ih _ (by omega) rfl (inside.2.1 alternative member).rhs (by omega)
      have good : SetIn (S.add (items (.«:» binder (grinAltBinders alternative)))) fv := good.mono fun k has => by
        simp only [Scope.add, items, List.map_cons, List.map_nil, List.cons_append, List.nil_append, List.mem_append,
          List.mem_cons] at has ⊢
        rcases has with has | has | has
        · exact .inr (.inl has)
        · exact .inl has
        · exact .inr (.inr has)
      obtain ⟨bound, u, eq₁, eq₂, good', _⟩ := good.without (space_scope (n := 0) (by
        simp only [Scope.length_add, items, List.length_cons]; omega))
      rw [freeAlternativeVars.eq_def]
      exact ⟨u, bind_eq eq (bind_eq eq₁ eq₂), good'⟩
    have all : ∃ fv, «freeExprVars.foldr.go» binder .Tip alternatives = some fv ∧ SetIn S fv := by
      clear h inside room ih simple
      induction alternatives with
      | «[]» => rw [«freeExprVars.foldr.go».eq_def]; exact ⟨_, rfl, setIn_empty⟩
      | «:» first rest ih =>
        obtain ⟨fv₁, eq₁, good₁⟩ := ih fun a member => each a (.tail _ member)
        obtain ⟨fv₂, eq₂, good₂⟩ := each first (.head _)
        obtain ⟨fv, eq, good, _⟩ := good₂.union good₁ small
        rw [«freeExprVars.foldr.go».eq_def]
        exact ⟨fv, bind_eq eq₁ (bind_eq eq₂ eq), good⟩
    obtain ⟨fv₁, eq₁, good₁⟩ := all
    obtain ⟨fv, eq, good, _⟩ := (freeValue inside.1.1).1.union good₁ small
    rw [freeExprVars.eq_def]
    exact ⟨fv, bind_eq eq₁ eq, good⟩

end Grin
