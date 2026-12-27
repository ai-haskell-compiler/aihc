import Grin.Correct

/-!
# The rules for a bind that do not apply

The generated code tries some rules before the general rule for a bind. Each
rule asks a question about the expression. This file proves that the questions
have an answer, and that the answer is "no" for the code of `inFragment`.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

variable {E : Env}

/-! ## Questions about lists -/

/-- The answer of a test that has an answer. -/
def answerOf (result : Option GHC.Types.Bool) : Bool :=
  match result with
  | some .True => true
  | _ => false

theorem answerOf_eq (h : ∃ answer, result = some (boolean answer)) : result = some (boolean (answerOf result)) := by
  obtain ⟨answer, rfl⟩ := h
  cases answer <;> rfl

theorem any_total {p : a → Option GHC.Types.Bool} {list : GHC.Types.«[]» a}
    (h : ∀ x ∈ items list, ∃ answer, p x = some (boolean answer)) :
    ∃ answer, ((GHC.Internal.Data.Foldable.any GHC.Types.«[]» a GHC.Internal.Foldable.«$fFoldable[]» p).bind fun f => f list) =
      some (boolean answer) :=
  ⟨_, any_eq fun x member => answerOf_eq (h x member)⟩

theorem all_total {p : a → Option GHC.Types.Bool} {list : GHC.Types.«[]» a}
    (h : ∀ x ∈ items list, ∃ answer, p x = some (boolean answer)) :
    ∃ answer, ((GHC.Internal.Data.Foldable.all GHC.Types.«[]» a GHC.Internal.Foldable.«$fFoldable[]» p).bind fun f => f list) =
      some (boolean answer) :=
  ⟨_, all_eq fun x member => answerOf_eq (h x member)⟩

theorem foldr_total {f : a → Option (GHC.Types.Bool → Option GHC.Types.Bool)} {list : GHC.Types.«[]» a}
    (h : ∀ x ∈ items list, ∀ rest, ∃ answer, (f x).bind (fun k => k (boolean rest)) = some (boolean answer)) (start : Bool) :
    ∃ answer, GHC.Internal.Base.«foldr.go» a GHC.Types.Bool f (boolean start) list = some (boolean answer) := by
  induction list with
  | «[]» => rw [GHC.Internal.Base.«foldr.go».eq_def]; exact ⟨start, rfl⟩
  | «:» x rest ih =>
    obtain ⟨result, eq⟩ := ih fun y member => h y (.tail _ member)
    obtain ⟨answer, eq'⟩ := h x (.head _) result
    rw [GHC.Internal.Base.«foldr.go».eq_def]
    exact ⟨answer, by simpa only [eq, Option.bind_some] using eq'⟩

/-- The next code after a question, when it does not use the answer. -/
theorem bind_total {b : Type} {last : Option b} {result : Option GHC.Types.Bool} {next : GHC.Types.Bool → Option b} (h : ∃ answer, result = some (boolean answer))
    (h' : ∀ answer, next (boolean answer) = last) : result.bind next = last := by
  obtain ⟨answer, eq⟩ := h
  exact bind_eq eq (h' answer)

/-! ## The rules for unboxed results -/

theorem unboxedCall_none (tables : Tables E) (base : SameBase E env) (good : Good E S e e' fv) :
    unboxedCall env xs e' body = some .Nothing := by
  unfold unboxedCall
  cases xs with
  | «[]» => rfl
  | «:» x rest =>
  cases rest with
  | «:» => rfl
  | «[]» =>
  cases e' <;> try rfl
  case GrinCall rep name vs =>
    have direct' := good.call _ name _ rfl
    simp only [direct, Bool.and_eq_true, Option.isNone_iff_eq_none] at direct'
    have lookup := (tables.workers.lookup functionName_orders (x := name)).trans (by rw [direct'.2])
    have test : ∃ answer, «$fEqGrinResultRep$c==» rep liftedResultRep = some (boolean answer) := by
      cases rep with
      | ResultForwarded => exact ⟨false, rfl⟩
      | ResultRep rep => exact ⟨_, repEq_eq _ _⟩
    obtain ⟨answer, test⟩ := test
    refine bind_eq test ?_
    cases answer
    · rfl
    · rw [base.workers]; exact bind_eq lookup rfl

theorem unboxedCase_none (tables : Tables E) (base : SameBase E env) (good : Good E S e e' fv)
    (inside : inFragment E S' body = true) (room : S'.length + weight body < space)
    (other : (hasCase e && unboxes E xs body) = false) : unboxedCase env xs e' body = some .Nothing := by
  unfold unboxedCase
  cases xs with
  | «[]» => rfl
  | «:» x rest =>
  cases rest with
  | «:» => rfl
  | «[]» =>
  cases body <;> try rfl
  case GrinBind ys source rest =>
  cases ys with
  | «[]» => rfl
  | «:» y more =>
  cases more with
  | «:» => rfl
  | «[]» =>
  cases source <;> try rfl
  case GrinFetch tag pointer =>
  cases tag <;> try rfl
  case GrinConstructor name arity =>
  dsimp only
  split
  case h_2 => rfl
  cases pointer <;> try rfl
  case GrinVarValue fetched =>
  obtain ⟨answer, isCase, reason⟩ := good.noCase
  refine bind_eq isCase ?_
  cases answer with
  | false => rfl
  | true =>
  show (match «$fEqGrinVar$c==» fetched x with
    | .True => _
    | .False => _) = _
  cases test : «$fEqGrinVar$c==» fetched x with
  | False => rfl
  | True =>
  have same := (varEq_iff _ _).mp test
  have length := Scope.length_add (S := S') (xs := items (.«:» y .«[]»))
  simp only [inFragment, Bool.and_eq_true] at inside
  simp only [weight] at room
  obtain ⟨free, freeEq, scope⟩ := free_exists inside.1.2 (by omega)
  obtain ⟨has, member, _⟩ := scope.member x
  refine bind_eq freeEq (bind_eq (bind_eq member rfl) ?_)
  rw [boolean_not]
  cases has with
  | true => rfl
  | false =>
  rw [base.constructors]
  refine bind_eq (tables.constructors.lookup text_orders) ?_
  simp only [reason rfl, Bool.true_and, unboxes, same, decide_true] at other
  cases found : (envConstructors E).get textOrder name with
  | none => rfl
  | some layouts =>
  rw [found] at other
  cases layouts with
  | «[]» => rfl
  | «:» layout layouts =>
  cases layout with
  | «[]» => rfl
  | «:» rep reps =>
  cases reps with
  | «:» => rfl
  | «[]» =>
  cases layouts with
  | «:» => rfl
  | «[]» =>
  have other : (!sameRep rep liftedGrinRep) = false := other
  refine bind_eq (bind_eq (repEq_eq _ _) rfl) ?_
  rw [boolean_not, other]
  rfl

/-! ## The rule that moves a call into the alternatives -/

/-- The body is not a chain of primitive calls that ends with an unknown
call, because the class does not have an unknown call. -/
theorem smallCall_false : ∀ {body : GrinExpr} {S} {n : GHC.Types.Int}, inFragment E S body = true → S.length + weight body < space →
    «distributeCaseCall.smallCall» x GHC.Types.Int GHC.Prim.Num.«$fNumInt» GHC.Internal.Classes.«$fOrdInt» n body = some .False := by
  intro body
  induction h : weight body using Nat.strongRecOn generalizing body with
  | _ size ih =>
  intro S n inside room
  rw [«distributeCaseCall.smallCall».eq_def]
  have ends : ∃ answer, ((GHC.Prim.Num.fromInteger GHC.Types.Int GHC.Prim.Num.«$fNumInt» (.IS (0 : Primop.«Int#»))).bind fun v =>
      ((GHC.Classes.«<=» GHC.Types.Int GHC.Internal.Classes.«$fOrdInt») n).bind fun f => f v) = some answer := by
    obtain ⟨n⟩ := n; exact ⟨_, rfl⟩
  obtain ⟨answer, ends⟩ := ends
  refine bind_eq ends ?_
  cases answer with
  | True => rfl
  | False =>
  cases body <;> try rfl
  case GrinApply => simp [inFragment] at inside
  case GrinBind ys source rest =>
  cases source <;> try rfl
  case GrinPrimitiveCall rep name vs =>
  have length := Scope.length_add (S := S) (xs := items ys)
  simp only [inFragment, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at inside
  simp only [weight] at room h
  refine bind_eq (notElem_eq (q := fun y => decide (key y = key x)) fun y _ => ?_) ?_
  · show some («$fEqGrinVar$c==» y x) = _
    have same := varEq_iff y x
    by_cases equal : key y = key x
    · rw [same.mpr equal]; simp [equal, boolean]
    · cases test : «$fEqGrinVar$c==» y x
      · simp [equal, boolean]
      · exact absurd (same.mp test) equal
  generalize (!(items ys).any fun y => decide (key y = key x)) = answer
  cases answer with
  | false => rfl
  | true =>
  obtain ⟨free, freeEq, scope, _⟩ := (Atom.prim (E := E) (rep := rep) (name := name) inside.1.1.1).free (space_scope room)
  obtain ⟨has, member, _⟩ := scope.member x
  refine bind_eq freeEq (bind_eq (bind_eq member rfl) ?_)
  rw [boolean_not]
  cases has with
  | true => rfl
  | false =>
  obtain ⟨n⟩ := n
  exact ih _ (by omega) rfl inside.1.2 (by omega)

theorem distributeCaseCall_false (scope : EnvIn env S) (second : inFragment E S' body = true)
    (room : S'.length + weight (.GrinCase v binder alternatives) + weight body < space) :
    distributeCaseCall env x binder alternatives body = some .False := by
  unfold distributeCaseCall
  refine bind_eq (bind_eq (length_eq _) rfl) ?_
  split
  · rfl
  have ends : ∀ e, ∃ answer, some (isMatchFailure e) = some (boolean answer) := by
    intro e
    cases isMatchFailure e
    · exact ⟨false, rfl⟩
    · exact ⟨true, rfl⟩
  refine bind_total (all_total fun alternative _ => ?_) fun answer => ?_
  · dsimp only
    repeat' split
    all_goals first | exact ⟨true, rfl⟩ | exact ends _
  cases answer with
  | false => rfl
  | true =>
  refine bind_total (any_total fun alternative _ => ?_) fun answer => ?_
  · repeat' split
    all_goals first
      | exact ⟨true, rfl⟩
      | exact ⟨false, rfl⟩
      | rw [knownNode_eq scope, Option.bind_some]
        repeat' split
        all_goals first | exact ⟨true, rfl⟩ | exact ⟨false, rfl⟩
  cases answer with
  | false => rfl
  | true =>
  obtain ⟨free, freeEq, inside⟩ := free_exists second (by omega)
  obtain ⟨left, leftEq, inside⟩ := inside.delete x (space_scope (n := weight body) (by omega))
  refine bind_total (foldr_total (start := true) fun alternative member rest => ?_) fun answer => ?_
  · have less := altWeight_le member
    simp only [weight] at room
    have small : Space (S'.add (items (.«:» binder (grinAltBinders alternative)))) := space_scope (n := 0) (by
      simp only [Scope.length_add, items, List.length_cons]; omega)
    obtain ⟨bound, boundEq, names, _⟩ := setIn_fromList (list := .«:» binder (grinAltBinders alternative))
      (S := S'.add (items (.«:» binder (grinAltBinders alternative)))) (fun y member => key_added member) small
    obtain ⟨answer, disjoint⟩ := (inside.mono fun k has => List.mem_append_right _ has).disjoint names small
    refine ⟨answer && rest, ?_⟩
    rw [← boolean_and]
    refine bind_eq rfl (bind_eq (bind_eq (bind_eq (bind_eq (bind_eq freeEq leftEq) rfl) rfl) ?_) rfl)
    exact bind_eq (bind_eq rfl boundEq) disjoint
  cases answer with
  | false => rfl
  | true => exact smallCall_false second (by omega)

end Grin
