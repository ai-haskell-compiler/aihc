import Grin.Equality
import Grin.Library

/-!
# Sets of variables

The simplifier keeps sets of variables. Each set has only variables that are in
scope, so the length of the scope limits the size of each set. This file has the
operations on such sets.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis

/-! ## Equal keys -/

theorem textOrder_eq {x y : Data.Text.Internal.Text} : textOrder x y = .eq ↔ nameOf x = nameOf y := by
  simp only [textOrder, compareLex, compareOn, Ordering.then_eq_eq, Std.compare_eq_iff_eq, nameOf, Prod.mk.injEq]

theorem varOrder_eq {x y : GrinVar} : varOrder x y = .eq ↔ key x = key y := by
  simp only [varOrder, pairOrder, pairValue, Ordering.then_eq_eq, textOrder_eq, intOrder, compareOn, Std.compare_eq_iff_eq,
    key, Prod.mk.injEq]

/-- The variables that are in scope, by their identity. -/
abbrev Scope := List (Name × Int)

abbrev Vars := Data.Set.Internal.Set GrinVar

/-- The variables of a set. -/
def In (fv : Vars) (k : Name × Int) : Prop := ∃ x, fv.Has varOrder x = true ∧ key x = k

theorem has_key {fv : Vars} (h : fv.Has varOrder x = true) (same : key x = key y) : fv.Has varOrder y = true := by
  rw [← h]; exact (has_congr (varOrder_eq.mpr same)).symm

theorem in_key : In fv (key x) ↔ fv.Has varOrder x = true :=
  ⟨fun ⟨_, has, same⟩ => has_key has same, fun has => ⟨x, has, rfl⟩⟩

/-- The set is correct, and its variables are in scope. -/
structure SetIn (S : Scope) (fv : Vars) : Prop where
  good : GoodSet varOrder fv
  inside : ∀ k, In fv k → k ∈ S

theorem SetIn.count (h : SetIn S fv) : fv.count ≤ S.length := by
  rw [← Data.Set.Internal.Set.length_toList]
  exact length_le_of_sorted (cmp := varOrder) (name := key) (fun _ _ => varOrder_eq) h.good.sorted fun x member =>
    h.inside _ ⟨x, has_iff.mpr ⟨x, member, self⟩, rfl⟩

theorem SetIn.mono (h : SetIn S fv) (more : ∀ k ∈ S, k ∈ S') : SetIn S' fv := ⟨h.good, fun k has => more k (h.inside k has)⟩

theorem setIn_empty : SetIn S .Tip := ⟨.empty, by rintro k ⟨x, has, _⟩; simp [Set.has_empty] at has⟩

theorem in_empty : ¬In .Tip k := by rintro ⟨x, has, _⟩; simp [Set.has_empty] at has

/-- The simplifier can also join two sets with variables of this scope. -/
def Space (S : Scope) : Prop := 2 * S.length + 2 < limit

theorem has_single {x y : GrinVar} : (Data.Set.Internal.singleton GrinVar x).Has varOrder y = true ↔ key x = key y := by
  have : (Data.Set.Internal.singleton GrinVar x).toList = [x] := rfl
  rw [Data.Set.Internal.Set.Has, this, has_iff]
  simp only [List.mem_singleton, exists_eq_left, varOrder_eq]
  exact eq_comm

theorem in_single : In (Data.Set.Internal.singleton GrinVar x) k ↔ k = key x :=
  ⟨fun ⟨_, has, same⟩ => same ▸ (has_single.mp has).symm, fun same => ⟨x, has_single.mpr rfl, same.symm⟩⟩

theorem setIn_single (h : key x ∈ S) : SetIn S (Data.Set.Internal.singleton GrinVar x) :=
  ⟨⟨⟨rfl, .inl (by simp [Data.Set.Internal.Set.count]), trivial, trivial⟩, sorted_single⟩, fun k has => in_single.mp has ▸ h⟩

theorem SetIn.member (h : SetIn S fv) (x : GrinVar) :
    ∃ answer, Data.Set.Internal.«member.go» GrinVar «$fOrdGrinVar» x fv = some (boolean answer) ∧ (answer = true ↔ In fv (key x)) :=
  ⟨_, h.good.member grinVar_orders, in_key.symm⟩

theorem SetIn.union (left : SetIn S s) (right : SetIn S t) (space : Space S) :
    ∃ u, Data.Set.Internal.union GrinVar «$fOrdGrinVar» s t = some u ∧ SetIn S u ∧ ∀ k, In u k ↔ In s k ∨ In t k := by
  have := left.count
  have := right.count
  obtain ⟨u, eq, good, _, has⟩ := left.good.union right.good grinVar_orders (by unfold Space at space; omega)
  have all : ∀ k, In u k ↔ In s k ∨ In t k := by
    intro k; simp only [In, has, Bool.or_eq_true, or_and_right, exists_or]
  exact ⟨u, eq, ⟨good, fun k h => ((all k).mp h).elim (left.inside k) (right.inside k)⟩, all⟩

theorem SetIn.insert (h : SetIn S fv) (name : key x ∈ S) (space : Space S) :
    ∃ u, Data.Set.Internal.insert GrinVar «$fOrdGrinVar» x fv = some u ∧ SetIn S u ∧ ∀ k, In u k ↔ k = key x ∨ In fv k := by
  have := h.count
  obtain ⟨u, eq, good, _, has⟩ := h.good.insert (x := x) grinVar_orders (by unfold Space at space; omega)
  have all : ∀ k, In u k ↔ k = key x ∨ In fv k := by
    intro k
    simp only [In, has, Bool.or_eq_true, or_and_right, exists_or, beq_iff_eq, varOrder_eq]
    refine or_congr ⟨fun ⟨_, same, same'⟩ => (same.trans same').symm, fun same => ⟨x, rfl, same.symm⟩⟩ .rfl
  exact ⟨u, eq, ⟨good, fun k h' => ((all k).mp h').elim (· ▸ name) (h.inside k)⟩, all⟩

theorem SetIn.delete (h : SetIn S fv) (x : GrinVar) (space : Space S) :
    ∃ u, Data.Set.Internal.«delete.go» GrinVar «$fOrdGrinVar» x fv = some u ∧ SetIn S u := by
  have := h.count
  obtain ⟨u, eq, good, _, has⟩ := h.good.delete (x := x) grinVar_orders (by unfold Space at space; omega)
  refine ⟨u, eq, good, ?_⟩
  rintro _ ⟨y, inside, rfl⟩
  rw [has, Bool.and_eq_true] at inside
  exact h.inside _ ⟨y, inside.2, rfl⟩

theorem SetIn.difference (left : SetIn S s) (right : GoodSet varOrder t) (space : Space S) :
    ∃ u, Data.Set.Internal.difference GrinVar «$fOrdGrinVar» s t = some u ∧ SetIn S u ∧ ∀ k, In u k ↔ In s k ∧ ¬In t k := by
  have := left.count
  obtain ⟨u, eq, good, _, has⟩ := left.good.difference right grinVar_orders (by unfold Space at space; omega)
  have all : ∀ k, In u k ↔ In s k ∧ ¬In t k := by
    intro k
    constructor
    · rintro ⟨x, inside, rfl⟩
      rw [has, Bool.and_eq_true, Bool.not_eq_true'] at inside
      exact ⟨⟨x, inside.2, rfl⟩, by rw [in_key, inside.1]; simp⟩
    · rintro ⟨⟨x, inside, rfl⟩, outside⟩
      rw [in_key, Bool.not_eq_true] at outside
      exact ⟨x, by rw [has, inside, outside]; rfl, rfl⟩
  exact ⟨u, eq, ⟨good, fun k h => left.inside k ((all k).mp h).1⟩, all⟩

theorem SetIn.disjoint (left : SetIn S s) (right : SetIn S t) (space : Space S) :
    ∃ answer, Data.Set.Internal.disjoint GrinVar «$fOrdGrinVar» s t = some (boolean answer) := by
  have := left.count
  have := right.count
  unfold Space at space
  obtain ⟨answer, eq, _⟩ := left.good.disjoint right.good grinVar_orders (by omega) (by omega)
  exact ⟨answer, eq⟩

/-- The list can be longer than the scope, because a variable can be in the list
more than one time. -/
theorem setIn_fromList {list : GHC.Types.«[]» GrinVar} (names : ∀ x ∈ items list, key x ∈ S) (space : Space S) :
    ∃ u, Data.Set.Internal.fromList GrinVar «$fOrdGrinVar» list = some u ∧ SetIn S u ∧ ∀ k, In u k ↔ ∃ x ∈ items list, key x = k := by
  have short : ∀ {xs before : List GrinVar}, Sorted varOrder xs → (∀ k, (∃ x ∈ xs, key x = k) ↔ ∃ x ∈ before, key x = k) →
      (∀ x ∈ before, key x ∈ S) → xs.length + 1 + 1 < limit := by
    intro xs before sorted same inside
    have := length_le_of_sorted (cmp := varOrder) (name := key) (fun _ _ => varOrder_eq) sorted fun x member =>
      let ⟨y, member', equal⟩ := (same _).mp ⟨x, member, rfl⟩
      equal ▸ inside y member'
    unfold Space at space; omega
  open Data.Set.Internal in
  obtain ⟨last, eq, ⟨sorted, small, shape⟩, elements, _⟩ := foldl_keeps (list := list)
    (f := fun a4 => some fun a5 => GHC.Internal.Base.flip GrinVar (SetBuilder GrinVar) (SetBuilder GrinVar)
      (fun a2 => some fun a3 => insertB GrinVar «$fOrdGrinVar» a2 a3) a4 a5)
    (Keep := fun before builder => BuilderValid varOrder 1 builder ∧
      (∀ k, (∃ x ∈ builderList builder, key x = k) ↔ ∃ x ∈ before, key x = k) ∧ ∀ x ∈ before, key x ∈ S)
    (by
      rintro before x builder member ⟨valid, elements, inside⟩
      obtain ⟨builder', eq, ⟨sorted, _, shape⟩, elements'⟩ := insertB_builds (x := x) (more := 0) grinVar_orders valid
      have all : ∀ k, (∃ y ∈ builderList builder', key y = k) ↔ ∃ y ∈ before ++ [x], key y = k := by
        intro k
        rw [elements']
        simp only [mem_insertion, List.mem_append, List.mem_singleton]
        constructor
        · rintro ⟨y, rfl | ⟨inside, _⟩, rfl⟩
          · exact ⟨_, .inr rfl, rfl⟩
          · obtain ⟨z, inside, same⟩ := (elements _).mp ⟨y, inside, rfl⟩
            exact ⟨z, .inl inside, same⟩
        · rintro ⟨y, inside | rfl, rfl⟩
          · obtain ⟨z, inside, same⟩ := (elements _).mpr ⟨y, inside, rfl⟩
            by_cases equal : varOrder x z = .eq
            · exact ⟨x, .inl rfl, (varOrder_eq.mp equal).trans same⟩
            · exact ⟨z, .inr ⟨inside, equal⟩, same⟩
          · exact ⟨_, .inl rfl, rfl⟩
      have inside : ∀ y ∈ before ++ [x], key y ∈ S := by
        simp only [List.mem_append, List.mem_singleton]
        rintro y (member' | rfl)
        · exact inside y member'
        · exact names y member
      exact ⟨builder', eq, ⟨sorted, short sorted all inside, shape⟩, all, inside⟩)
    (state := .BAsc .Nada) ⟨⟨sorted_nil, by simp [builderList, Stack.toList, limit], trivial⟩, by simp [builderList, Stack.toList], by simp⟩
  open Data.Set.Internal in
  have builds : Builds (fromList GrinVar «$fOrdGrinVar» list) (builderList last) := by
    simp only [fromList, «$WBAsc», eq, Option.bind_some]
    cases last with
    | BSet t => exact ⟨t, rfl, shape, rfl⟩
    | BAsc stack => exact ascLinkAll_builds shape (by simp only [builderList] at small; omega)
  obtain ⟨u, eq', valid, elements'⟩ := builds
  have all : ∀ k, In u k ↔ ∃ x ∈ items list, key x = k := by
    intro k
    rw [← elements, ← elements']
    constructor
    · rintro ⟨x, has, same⟩
      obtain ⟨y, member, equal⟩ := has_iff.mp has
      exact ⟨y, member, (varOrder_eq.mp equal).symm.trans same⟩
    · rintro ⟨x, member, same⟩
      exact ⟨x, has_iff.mpr ⟨x, member, self⟩, same⟩
  exact ⟨u, eq', ⟨⟨valid, elements' ▸ sorted⟩, fun k has => let ⟨x, member, same⟩ := (all k).mp has; same ▸ names x member⟩, all⟩

/-! ## Free variables of operands -/

/-- A variable occurs in the operands. -/
def Occurs (vs : List GrinValue) (k : Name × Int) : Prop := ∃ x, .GrinVarValue x ∈ vs ∧ key x = k

/-- The variables of an operand are in scope. -/
def ValueIn (S : Scope) : GrinValue → Prop
  | .GrinVarValue x => key x ∈ S
  | _ => True

theorem occurs_nil : ¬Occurs [] k := by simp [Occurs]

theorem occurs_cons : Occurs (v :: vs) k ↔ Occurs [v] k ∨ Occurs vs k := by
  simp only [Occurs, List.mem_cons, List.not_mem_nil, or_false, or_and_right, exists_or]

theorem occurs_var {x : GrinVar} : Occurs [.GrinVarValue x] k ↔ k = key x := by
  simp only [Occurs, List.mem_singleton, GrinValue.GrinVarValue.injEq, exists_eq_left]
  exact eq_comm

theorem values_in : (∀ v ∈ vs, ValueIn S v) ↔ ∀ k, Occurs vs k → k ∈ S := by
  constructor
  · rintro h k ⟨x, member, rfl⟩; exact h _ member
  · intro h v member
    cases v with
    | GrinVarValue x => exact h _ ⟨x, member, rfl⟩
    | _ => trivial

theorem freeValue (inside : ValueIn S v) : SetIn S (freeValueVars v) ∧ ∀ k, In (freeValueVars v) k ↔ Occurs [v] k := by
  cases v with
  | GrinVarValue x => exact ⟨setIn_single inside, fun k => in_single.trans occurs_var.symm⟩
  | _ => exact ⟨setIn_empty, fun k => iff_of_false in_empty (by simp [Occurs])⟩

/-- `foldMap` of a function that gives a set for each element. -/
theorem foldMap_sets {a : Type} {f : a → Option Vars} {Q : a → Name × Int → Prop} {list : GHC.Types.«[]» a}
    (each : ∀ x ∈ items list, ∃ fv, f x = some fv ∧ SetIn S fv ∧ ∀ k, In fv k ↔ Q x k) (space : Space S) :
    ∃ fv, GHC.Internal.Foldable.«$fFoldable[]$cfoldMap» Vars a (Data.Set.Internal.«$fMonoidSeta» GrinVar «$fOrdGrinVar») f list = some fv ∧
      SetIn S fv ∧ ∀ k, In fv k ↔ ∃ x ∈ items list, Q x k := by
  unfold GHC.Internal.Foldable.«$fFoldable[]$cfoldMap»
  dsimp only
  induction list with
  | «[]» => rw [GHC.Internal.Base.«foldr.go».eq_def]; exact ⟨_, rfl, setIn_empty, fun k => iff_of_false in_empty (by simp [items])⟩
  | «:» x rest ih =>
    simp only [items, List.mem_cons, forall_eq_or_imp] at each
    obtain ⟨fv, eq, good, has⟩ := each.1
    obtain ⟨fv', eq', good', has'⟩ := ih each.2
    obtain ⟨u, eq'', good'', has''⟩ := good.union good' space
    rw [GHC.Internal.Base.«foldr.go».eq_def]
    refine ⟨u, ?_, good'', fun k => ?_⟩
    · simp only [eq', Option.bind_some, eq]
      exact eq''
    · simp only [has'', has, has', items, List.mem_cons, exists_eq_or_imp]

theorem freeValues {vs : GHC.Types.«[]» GrinValue} (inside : ∀ v ∈ items vs, ValueIn S v) (space : Space S) :
    ∃ fv, GHC.Internal.Foldable.«$fFoldable[]$cfoldMap» Vars GrinValue (Data.Set.Internal.«$fMonoidSeta» GrinVar «$fOrdGrinVar»)
        (fun v => some (freeValueVars v)) vs = some fv ∧ SetIn S fv ∧ ∀ k, In fv k ↔ Occurs (items vs) k := by
  obtain ⟨fv, eq, good, has⟩ := foldMap_sets (Q := fun v k => Occurs [v] k)
    (fun v member => ⟨_, rfl, freeValue (inside v member)⟩) space
  refine ⟨fv, eq, good, fun k => (has k).trans ⟨?_, ?_⟩⟩
  · rintro ⟨v, member, x, one, same⟩; exact ⟨x, List.mem_singleton.mp one ▸ member, same⟩
  · rintro ⟨x, member, same⟩; exact ⟨_, member, x, .head _, same⟩

end Grin
