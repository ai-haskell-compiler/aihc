import Grin.BindResults

/-!
# The code that the theorem includes

`inFragment` is a test, so a program can count the functions that the theorem
includes. `proofs/README.md` tells which forms are not in the class, and why.
-/

namespace Grin

open Aihc.Grin.Syntax Aihc.Grin.Analysis Aihc.Grin.Simplify

instance : Decidable (ValueIn S v) := by
  cases v <;> simp only [ValueIn] <;> infer_instance

instance : Decidable (Fresh S xs) := by
  unfold Fresh; infer_instance

/-- The simplifier does not inline this function, and it has no worker for
its result. -/
def direct (E : Env) (f : FunctionName) : Bool :=
  (E.envUnfoldings.lookup f).isNone && (E.envBoxWorkers.lookup f).isNone

/-- The expression has a case. The rule `unboxedCase` needs one. -/
def hasCase : GrinExpr → Bool
  | .GrinCase _ _ _ => true
  | .GrinBind _ e body => hasCase e || hasCase body
  | _ => false

/-- The body immediately reads the one unlifted field of a box. The rule
`unboxedCase` applies to such a body only. -/
def unboxes (E : Env) (xs : List GrinVar) (body : GrinExpr) : Bool :=
  match xs, body with
  | [x], .GrinBind [_] (.GrinFetch (.GrinConstructor name 0) (.GrinVarValue y)) _ =>
    y == x && match E.envConstructors.lookup name with
      | some [[rep]] => rep != liftedGrinRep
      | _ => false
  | _, _ => false

mutual
/-- The theorem includes the expression. `S` has the variables in scope. -/
def inFragment (E : Env) (S : Scope) (e : GrinExpr) : Bool :=
  match e with
  | .GrinConstant vs | .GrinPrimitiveCall _ _ vs => vs.all fun v => ValueIn S v
  | .GrinStore n => n.grinNodeFields.all fun v => ValueIn S v
  | .GrinEval .EvalUpdate _ v | .GrinFetch _ v => ValueIn S v
  | .GrinCall _ f vs => direct E f && vs.all fun v => ValueIn S v
  | .GrinBind xs e body =>
    inFragment E S e && Fresh S xs && inFragment E (S.add xs) body && !(hasCase e && unboxes E xs body)
  | .GrinCase v binder alternatives =>
    ValueIn S v && Fresh S [binder] && altsInFragment E (S.add [binder]) alternatives
  | _ => false
termination_by structural e

/-- Only a data alternative has binders. A default alternative is the last. -/
def altsInFragment (E : Env) (S : Scope) (alternatives : List GrinAlt) : Bool :=
  match alternatives with
  | [] => true
  | alternative :: rest =>
    altInFragment E S alternative && altsInFragment E S rest &&
      (rest.isEmpty || alternative.grinAltCon != .GrinDefaultAlt)
termination_by structural alternatives

def altInFragment (E : Env) (S : Scope) (alternative : GrinAlt) : Bool :=
  match alternative with
  | ⟨con, xs, rhs⟩ => (xs.isEmpty || con matches .GrinDataAlt _ _) && Fresh S xs && inFragment E (S.add xs) rhs
termination_by structural alternative
end

/-! ## Facts about the class -/

/-- Only the last alternative can be a default alternative. -/
def DefaultLast : List GrinAlt → Prop
  | [] => True
  | alternative :: rest => (alternative.grinAltCon = .GrinDefaultAlt → rest = []) ∧ DefaultLast rest

/-- The conditions for one alternative. -/
structure AltIn (E : Env) (S : Scope) (alternative : GrinAlt) : Prop where
  plain : (∀ name arity, alternative.grinAltCon ≠ .GrinDataAlt name arity) → alternative.grinAltBinders = []
  fresh : Fresh S alternative.grinAltBinders
  rhs : inFragment E (S.add alternative.grinAltBinders) alternative.grinAltRhs = true

theorem con_default {c : GrinAltCon} : (c == .GrinDefaultAlt) = true ↔ c = .GrinDefaultAlt := by
  change c.beq _ = true ↔ _
  cases c <;> simp [GrinAltCon.beq]

theorem altInFragment_iff : altInFragment E S alternative = true ↔ AltIn E S alternative := by
  obtain ⟨con, xs, rhs⟩ := alternative
  simp only [altInFragment, Bool.and_eq_true, Bool.or_eq_true, List.isEmpty_iff, decide_eq_true_eq]
  constructor
  · rintro ⟨⟨plain, fresh⟩, inside⟩
    refine ⟨fun other => ?_, fresh, inside⟩
    rcases plain with plain | plain
    · exact plain
    · cases con <;> simp_all
  · rintro ⟨plain, fresh, inside⟩
    refine ⟨⟨?_, fresh⟩, inside⟩
    cases con <;> simp_all

theorem altsInFragment_iff : altsInFragment E S alternatives = true ↔
    (∀ alternative ∈ alternatives, AltIn E S alternative) ∧ DefaultLast alternatives := by
  induction alternatives with
  | nil => simp [altsInFragment, DefaultLast]
  | cons alternative rest ih =>
    simp only [altsInFragment, Bool.and_eq_true, altInFragment_iff, ih, Bool.or_eq_true, List.isEmpty_iff,
      bne, Bool.not_eq_true', List.mem_cons, forall_eq_or_imp, DefaultLast]
    have : (alternative.grinAltCon == GrinAltCon.GrinDefaultAlt) = false ↔
        ¬alternative.grinAltCon = .GrinDefaultAlt := by
      rw [← con_default, Bool.not_eq_true]
    rw [this]
    grind

/-- The class depends only on the names in the scope and not on their order. -/
theorem Fresh.congr (h : Fresh S xs) (same : ∀ k, k ∈ S' → k ∈ S) : Fresh S' xs :=
  ⟨h.1, fun x member inside => h.2 x member (same _ inside)⟩

theorem inFragment_congr : ∀ {e S S'}, (∀ k, k ∈ S ↔ k ∈ S') → inFragment E S e = true → inFragment E S' e = true := by
  intro e
  induction h : sizeOf e using Nat.strongRecOn generalizing e with
  | _ size ih =>
    intro S S' same inside
    have value : ∀ {v}, ValueIn S v → ValueIn S' v := fun h => h.mono fun k => (same k).mp
    have more : ∀ {xs : List GrinVar} k, k ∈ S.add xs ↔ k ∈ S'.add xs := by
      intro xs k; simp only [Scope.add, List.mem_append, same]
    unfold inFragment at inside ⊢
    split at inside <;> simp only [Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq, reduceCtorEq,
      Bool.not_eq_eq_eq_not, Bool.not_true] at inside ⊢
    · exact fun v member => value (inside v member)
    · exact fun v member => value (inside v member)
    · exact fun v member => value (inside v member)
    · exact value inside
    · exact value inside
    · exact ⟨inside.1, fun v member => value (inside.2 v member)⟩
    · obtain ⟨⟨⟨first, fresh⟩, second⟩, other⟩ := inside
      exact ⟨⟨⟨ih _ (by simp at h; omega) rfl same first, fresh.congr fun k => (same k).mpr⟩,
        ih _ (by simp at h; omega) rfl more second⟩, other⟩
    · obtain ⟨⟨scrutinee, fresh⟩, alternatives⟩ := inside
      refine ⟨⟨value scrutinee, fresh.congr fun k => (same k).mpr⟩, ?_⟩
      rw [altsInFragment_iff] at alternatives ⊢
      refine ⟨fun alternative member => ?_, alternatives.2⟩
      obtain ⟨plain, fresh, rhs⟩ := alternatives.1 alternative member
      have := smaller_rhs member
      exact ⟨plain, fresh.congr fun k => (more k).mpr, ih _ (by simp at h; omega) rfl
        (fun k => by simp only [Scope.add, List.mem_append, same]) rhs⟩

/-! ## The size of an expression

The simplifier replaces a case with a chain of binds. The weight of the chain
is smaller. -/

mutual
def weight (e : GrinExpr) : Nat :=
  match e with
  | .GrinBind _ e body => 1 + weight e + weight body
  | .GrinCase _ _ alternatives => 2 + weights alternatives
  | _ => 1
termination_by structural e

def weights (alternatives : List GrinAlt) : Nat :=
  match alternatives with
  | [] => 0
  | alternative :: rest => altWeight alternative + weights rest
termination_by structural alternatives

def altWeight (alternative : GrinAlt) : Nat :=
  match alternative with
  | ⟨_, xs, rhs⟩ => 1 + 2 * xs.length + weight rhs
termination_by structural alternative
end

theorem altWeight_le {alternatives : List GrinAlt} (member : alternative ∈ alternatives) :
    1 + 2 * alternative.grinAltBinders.length + weight alternative.grinAltRhs ≤ weights alternatives := by
  induction alternatives with
  | nil => simp at member
  | cons first rest ih =>
    simp only [weights]
    cases member with
    | head => cases alternative; simp only [altWeight]; omega
    | tail _ member => have := ih member; omega

theorem weight_bindCopies : weight (bindCopies copies rhs) = 2 * copies.length + weight rhs := by
  induction copies with
  | nil => simp [bindCopies, Hs.foldr_eq]
  | cons copy rest ih =>
    have : bindCopies (copy :: rest) rhs = .GrinBind [copy.1] (.GrinConstant [copy.2]) (bindCopies rest rhs) := rfl
    simp only [this, weight, ih, List.length_cons]
    omega

/-! ## A chain of copies -/

variable {P : Program} {L : Level}

theorem inFragment_copies : ∀ {xs : List GrinVar} {vs : List GrinValue} {S}, xs.length = vs.length → Fresh S xs →
    (∀ v ∈ vs, ValueIn S v) → inFragment E (S.add xs) rhs = true →
    inFragment E S (bindCopies (GHC.Internal.List.zip xs vs) rhs) = true
  | [], [], _, _, _, _, h => h
  | x :: xs, v :: vs, S, length, fresh, fields, h => by
    have chain : bindCopies (GHC.Internal.List.zip (x :: xs) (v :: vs)) rhs =
      .GrinBind [x] (.GrinConstant [v]) (bindCopies (GHC.Internal.List.zip xs vs) rhs) := rfl
    simp only [Fresh, List.map_cons, List.nodup_cons, List.mem_cons, forall_eq_or_imp] at fresh
    have fresh' : Fresh (S.add [x]) xs := by
      refine ⟨fresh.1.2, fun y member => ?_⟩
      simp only [Scope.add, List.map_cons, List.map_nil, List.mem_append, List.mem_singleton, not_or]
      exact ⟨fun same => fresh.1.1 (List.mem_map.mpr ⟨y, member, same⟩), fresh.2.2 y member⟩
    have rest := inFragment_copies (E := E) (rhs := rhs) (Nat.succ.inj length) fresh'
      (fun w member => (fields w (.tail _ member)).add)
      (inFragment_congr (fun k => by simp [Scope.add, or_left_comm]) h)
    rw [chain, inFragment]
    simp only [inFragment, List.all_cons, List.all_nil, Bool.and_true, Bool.and_eq_true, decide_eq_true_eq,
      hasCase, Bool.false_and, Bool.not_false]
    exact ⟨⟨fields v (.head _), by simp [Fresh, fresh.2.1]⟩, rest⟩

/-- The chain gives the binders the values of the fields. -/
theorem exec_copies : ∀ {xs : List GrinVar} {vs : List GrinValue} {S : Scope} {ρ : Rho} {ws},
    xs.length = vs.length → Fresh S xs → (∀ v ∈ vs, ValueIn S v) → values P ρ vs = some ws →
    exec P L ρ (bindCopies (GHC.Internal.List.zip xs vs) rhs) H = exec P L (ρ.bind xs ws) rhs H
  | [], [], _, _, _, _, _, _, found => by cases found; rfl
  | x :: xs, v :: vs, S, ρ, ws, length, fresh, fields, found => by
    have chain : bindCopies (GHC.Internal.List.zip (x :: xs) (v :: vs)) rhs =
      .GrinBind [x] (.GrinConstant [v]) (bindCopies (GHC.Internal.List.zip xs vs) rhs) := rfl
    simp only [values] at found
    split at found
    · next w ws first rest =>
      cases found
      simp only [Fresh, List.map_cons, List.nodup_cons, List.mem_cons, forall_eq_or_imp] at fresh
      have one : Fresh S [x] := by simp [Fresh, fresh.2.1]
      have kept : values P (ρ.bind [x] [w]) vs = some ws :=
        (values_fresh one fun u member => fields u (.tail _ member)).trans rest
      rw [chain, exec, exec]
      simp only [values, first, Res.andThen, List.length_singleton, ite_true]
      exact exec_copies (Nat.succ.inj length) ⟨fresh.1.2, fresh.2.2⟩ (fun u member => fields u (.tail _ member)) kept
    · simp at found

/-! ## The selected alternative -/

/-- `find` for a data alternative and for the default alternative gives the
first alternative that matches. A default alternative must be the last. -/
theorem select_data {tag : GrinNodeTag} (con : tag = .GrinConstructor name 0) (last : DefaultLast alternatives)
    (plain : ∀ alternative ∈ alternatives, AltIn E S alternative)
    (found : (GHC.Internal.Data.Foldable.find (fun x => isDataAlt name x.grinAltCon) alternatives <|>
      GHC.Internal.Data.Foldable.find (fun x => (· == GrinAltCon.GrinDefaultAlt) x.grinAltCon) alternatives) = some alternative) :
    (∃ arity, alternative.grinAltCon = .GrinDataAlt name arity ∧
        (alternative.grinAltBinders.length = ws.length → select w (.node tag ws) alternatives = some (alternative, ws))) ∨
      (alternative.grinAltCon = .GrinDefaultAlt ∧ alternative.grinAltBinders = [] ∧
        select w (.node tag ws) alternatives = some (alternative, [])) := by
  subst con
  induction alternatives with
  | nil => simp [Hs.find_eq] at found
  | cons first rest ih =>
    have ih := ih last.2 fun a member => plain a (.tail _ member)
    have firstIn := plain first (.head _)
    obtain ⟨con, xs, rhs⟩ := first
    simp only [Hs.find_eq, List.find?_cons] at found ih
    cases con with
    | GrinDefaultAlt =>
      obtain rfl := last.1 rfl
      obtain rfl := firstIn.plain (by simp)
      simp [isDataAlt, con_default.mpr] at found
      subst found
      exact .inr ⟨rfl, rfl, by simp [select, matchAlt]⟩
    | GrinLitAlt l =>
      have no : ((GrinAltCon.GrinLitAlt l) == .GrinDefaultAlt) = false := rfl
      simp only [isDataAlt, no] at found
      simpa only [select, matchAlt] using ih found
    | GrinDataAlt other arity =>
      have no : ((GrinAltCon.GrinDataAlt other arity) == .GrinDefaultAlt) = false := rfl
      simp only [isDataAlt, no] at found
      by_cases same : other = name
      · subst same
        simp at found
        subst found
        refine .inl ⟨arity, rfl, fun length => ?_⟩
        simp only at length
        simp [select, matchAlt, length]
      · simp only [beq_eq_false_iff_ne.mpr same] at found
        have : matchAlt w (.node (.GrinConstructor name 0) ws) ⟨.GrinDataAlt other arity, xs, rhs⟩ = none := by
          simp [matchAlt, same]
        simpa only [select, this] using ih found

theorem select_literal (last : DefaultLast alternatives)
    (plain : ∀ alternative ∈ alternatives, AltIn E S alternative)
    (found : (GHC.Internal.Data.Foldable.find (fun x => (· == GrinAltCon.GrinLitAlt l) x.grinAltCon) alternatives <|>
      GHC.Internal.Data.Foldable.find (fun x => (· == GrinAltCon.GrinDefaultAlt) x.grinAltCon) alternatives) = some alternative) :
    alternative.grinAltBinders = [] ∧ select w (.lit l) alternatives = some (alternative, []) := by
  induction alternatives with
  | nil => simp [Hs.find_eq] at found
  | cons first rest ih =>
    have ih := ih last.2 fun a member => plain a (.tail _ member)
    have firstIn := plain first (.head _)
    obtain ⟨con, xs, rhs⟩ := first
    simp only [Hs.find_eq, List.find?_cons] at found ih
    cases con with
    | GrinDefaultAlt =>
      obtain rfl := last.1 rfl
      obtain rfl := firstIn.plain (by simp)
      have no : ((GrinAltCon.GrinDefaultAlt) == .GrinLitAlt l) = false := rfl
      simp [no, con_default.mpr] at found
      subst found
      exact ⟨rfl, by simp [select, matchAlt]⟩
    | GrinDataAlt other arity =>
      have no : ((GrinAltCon.GrinDataAlt other arity) == .GrinDefaultAlt) = false := rfl
      have no' : ((GrinAltCon.GrinDataAlt other arity) == .GrinLitAlt l) = false := rfl
      simp only [no, no'] at found
      simpa only [select, matchAlt] using ih found
    | GrinLitAlt l' =>
      obtain rfl := firstIn.plain (by simp)
      have no : ((GrinAltCon.GrinLitAlt l') == .GrinDefaultAlt) = false := rfl
      have test : ((GrinAltCon.GrinLitAlt l') == .GrinLitAlt l) = (l' == l) := rfl
      simp only [no, test] at found
      cases same : l' == l with
      | true =>
        simp [same] at found
        subst found
        exact ⟨rfl, by simp [select, matchAlt, same]⟩
      | false =>
        simp only [same] at found
        simpa [select, matchAlt, same] using ih found

theorem find_mem {alternatives : List GrinAlt}
    (found : (GHC.Internal.Data.Foldable.find p alternatives <|> GHC.Internal.Data.Foldable.find q alternatives) = some alternative) :
    alternative ∈ alternatives := by
  simp only [Hs.find_eq] at found
  cases first : List.find? p alternatives with
  | some a => simp [first] at found; subst found; exact List.mem_of_find?_eq_some first
  | none => simp [first] at found; exact List.mem_of_find?_eq_some found

end Grin
