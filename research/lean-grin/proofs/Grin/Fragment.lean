import Grin.BindResults

/-!
# The code that the theorem includes

`inFragment` is a test, so a program can count the functions that the theorem
includes. `proofs/README.md` tells which forms are not in the class, and why.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

instance : Decidable (ValueIn S v) := by
  cases v <;> simp only [ValueIn] <;> infer_instance

instance : Decidable (Fresh S xs) := by
  unfold Fresh; infer_instance

/-- The simplifier does not inline this function, and it has no worker for
its result. -/
def direct (E : Env) (f : FunctionName) : Bool :=
  ((envUnfoldings E).get textOrder f).isNone && ((envBoxWorkers E).get textOrder f).isNone

/-- The expression has a case. The rule `unboxedCase` needs one. -/
def hasCase : GrinExpr → Bool
  | .GrinCase _ _ _ => true
  | .GrinBind _ e body => hasCase e || hasCase body
  | _ => false

/-- The body immediately reads the one unlifted field of a box. The rule
`unboxedCase` applies to such a body only. -/
def unboxes (E : Env) (xs : GHC.Types.«[]» GrinVar) (body : GrinExpr) : Bool :=
  match xs, body with
  | .«:» x .«[]», .GrinBind (.«:» _ .«[]») (.GrinFetch (.GrinConstructor name _) (.GrinVarValue y)) _ =>
    key y = key x && match (envConstructors E).get textOrder name with
      | some (.«:» (.«:» rep .«[]») .«[]») => !sameRep rep liftedGrinRep
      | _ => false
  | _, _ => false

/-- The code can compare the scrutinee with the alternative. The generated
operator `==` has no result for some literals: the comparison of two addresses
reads the memory, and the model has no memory for them. -/
def comparable : GrinValue → GrinAltCon → Bool
  | .GrinLitValue l, .GrinLitAlt l' => («$fEqGrinLiteral$c==» l' l).isSome
  | _, _ => true

def isNil : GHC.Types.«[]» a → Bool
  | .«[]» => true
  | _ => false

def isDefault : GrinAltCon → Bool
  | .GrinDefaultAlt => true
  | _ => false

def isData : GrinAltCon → Bool
  | .GrinDataAlt _ _ => true
  | _ => false

mutual
/-- The theorem includes the expression. `S` has the variables in scope. -/
def inFragment (E : Env) (S : Scope) (e : GrinExpr) : Bool :=
  match e with
  | .GrinConstant vs | .GrinPrimitiveCall _ _ vs => (items vs).all fun v => ValueIn S v
  | .GrinStore n => (items (grinNodeFields n)).all fun v => ValueIn S v
  | .GrinEval .EvalUpdate _ v | .GrinFetch _ v => ValueIn S v
  | .GrinCall _ f vs => direct E f && (items vs).all fun v => ValueIn S v
  | .GrinBind xs e body =>
    inFragment E S e && Fresh S (items xs) && inFragment E (S.add (items xs)) body && !(hasCase e && unboxes E xs body)
  | .GrinCase v binder alternatives =>
    ValueIn S v && Fresh S [binder] && altsInFragment E (S.add [binder]) v alternatives
  | _ => false
termination_by structural e

/-- Only a data alternative has binders. A default alternative is the last. -/
def altsInFragment (E : Env) (S : Scope) (v : GrinValue) (alternatives : GHC.Types.«[]» GrinAlt) : Bool :=
  match alternatives with
  | .«[]» => true
  | .«:» alternative rest =>
    altInFragment E S v alternative && altsInFragment E S v rest &&
      (isNil rest || !isDefault (grinAltCon alternative))
termination_by structural alternatives

def altInFragment (E : Env) (S : Scope) (v : GrinValue) (alternative : GrinAlt) : Bool :=
  match alternative with
  | .GrinAlt con xs rhs =>
    comparable v con && (isNil xs || isData con) && Fresh S (items xs) && inFragment E (S.add (items xs)) rhs
termination_by structural alternative
end

/-! ## Facts about the class -/

/-- Only the last alternative can be a default alternative. -/
def DefaultLast : List GrinAlt → Prop
  | [] => True
  | alternative :: rest => (isDefault (grinAltCon alternative) = true → rest = []) ∧ DefaultLast rest

/-- The conditions for one alternative. -/
structure AltIn (E : Env) (S : Scope) (v : GrinValue) (alternative : GrinAlt) : Prop where
  compares : comparable v (grinAltCon alternative) = true
  plain : isData (grinAltCon alternative) = false → grinAltBinders alternative = .«[]»
  fresh : Fresh S (items (grinAltBinders alternative))
  rhs : inFragment E (S.add (items (grinAltBinders alternative))) (grinAltRhs alternative) = true

theorem isNil_iff {list : GHC.Types.«[]» a} : isNil list = true ↔ list = .«[]» := by cases list <;> simp [isNil]

theorem altInFragment_iff : altInFragment E S v alternative = true ↔ AltIn E S v alternative := by
  obtain ⟨con, xs, rhs⟩ := alternative
  simp only [altInFragment, Bool.and_eq_true, Bool.or_eq_true, decide_eq_true_eq]
  constructor
  · rintro ⟨⟨⟨compares, plain⟩, fresh⟩, inside⟩
    exact ⟨compares, fun other => isNil_iff.mp (plain.resolve_right (by simpa [grinAltCon] using other)), fresh, inside⟩
  · rintro ⟨compares, plain, fresh, inside⟩
    refine ⟨⟨⟨compares, ?_⟩, fresh⟩, inside⟩
    simp only [grinAltCon, grinAltBinders] at plain
    cases data : isData con with
    | true => exact .inr rfl
    | false => rw [plain data]; exact .inl rfl

theorem altsInFragment_iff {alternatives : GHC.Types.«[]» GrinAlt} : altsInFragment E S v alternatives = true ↔
    (∀ alternative ∈ items alternatives, AltIn E S v alternative) ∧ DefaultLast (items alternatives) := by
  induction alternatives with
  | «[]» => simp [altsInFragment, DefaultLast, items]
  | «:» alternative rest ih =>
    have nil : (rest = .«[]») ↔ items rest = [] := by cases rest <;> simp [items]
    simp only [altsInFragment, Bool.and_eq_true, altInFragment_iff, ih, Bool.or_eq_true,
      Bool.not_eq_true', items, List.mem_cons, forall_eq_or_imp, DefaultLast]
    constructor
    · rintro ⟨⟨first, each, last⟩, only⟩
      exact ⟨⟨first, each⟩, fun default => nil.mp (isNil_iff.mp (only.resolve_right (by simp [default]))), last⟩
    · rintro ⟨⟨first, each⟩, only, last⟩
      refine ⟨⟨first, each, last⟩, ?_⟩
      cases default : isDefault (grinAltCon alternative) with
      | true => exact .inl (isNil_iff.mpr (nil.mpr (only default)))
      | false => exact .inr rfl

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
      obtain ⟨compares, plain, fresh, rhs⟩ := alternatives.1 alternative member
      have := smaller_rhs member
      exact ⟨compares, plain, fresh.congr fun k => (more k).mpr, ih _ (by simp at h; omega) rfl
        (fun k => by simp only [Scope.add, List.mem_append, same]) rhs⟩

/-! ## The size of an expression

The simplifier replaces a case with a chain of binds. The weight of the chain
is smaller. The weight also limits the number of binders, the number of fields
in a store, and the number of claims that the simplifier adds. -/

mutual
def weight (e : GrinExpr) : Nat :=
  match e with
  | .GrinBind xs e body => 1 + (items xs).length + weight e + weight body
  | .GrinCase _ _ alternatives => 4 + weights alternatives
  | .GrinStore n => 1 + (items (grinNodeFields n)).length
  | _ => 1
termination_by structural e

def weights (alternatives : GHC.Types.«[]» GrinAlt) : Nat :=
  match alternatives with
  | .«[]» => 0
  | .«:» alternative rest => altWeight alternative + weights rest
termination_by structural alternatives

def altWeight (alternative : GrinAlt) : Nat :=
  match alternative with
  | .GrinAlt _ xs rhs => 3 * (items xs).length + weight rhs
termination_by structural alternative
end

theorem altWeight_le {alternatives : GHC.Types.«[]» GrinAlt} (member : alternative ∈ items alternatives) :
    3 * (items (grinAltBinders alternative)).length + weight (grinAltRhs alternative) ≤ weights alternatives := by
  induction alternatives with
  | «[]» => simp [items] at member
  | «:» first rest ih =>
    simp only [weights]
    simp only [items, List.mem_cons] at member
    rcases member with rfl | member
    · cases alternative; simp only [altWeight, grinAltBinders, grinAltRhs]; omega
    · have := ih member; omega

/-! ## A chain of copies -/

/-- The chain of binds that `bindCopies` makes: one copy of a value for each
binder. -/
def copies : List GrinVar → List GrinValue → GrinExpr → GrinExpr
  | x :: xs, v :: vs, rhs => .GrinBind (.«:» x .«[]») (.GrinConstant (.«:» v .«[]»)) (copies xs vs rhs)
  | _, _, rhs => rhs

/-- The code of `bindCopies`. The compiler puts it in some callers. -/
theorem copies_eq {list : GHC.Types.«[]» (GHC.Tuple.Tuple2 GrinVar GrinValue)} {xs : List GrinVar} {vs : List GrinValue}
    (h : items list = List.zipWith .«(,)» xs vs) : bindCopies list rhs = some (copies xs vs rhs) := by
  have step := foldr_eq (list := list) (start := rhs)
    (f := fun a0 => some fun a1 => some (match a0 with
      | .«(,)» var value => «$WGrinBind» (.«:» var .«[]») («$WGrinConstant» (.«:» value .«[]»)) a1))
    (g := fun p rest => .GrinBind (.«:» (pairValue p).1 .«[]») (.GrinConstant (.«:» (pairValue p).2 .«[]»)) rest)
    (fun p _ rest => by cases p; rfl)
  refine step.trans (congrArg some ?_)
  rw [h]
  clear step h
  induction xs generalizing vs with
  | nil => rfl
  | cons x xs ih =>
    cases vs with
    | nil => rfl
    | cons v vs =>
      simp only [List.zipWith_cons_cons, List.foldr_cons, copies]
      exact congrArg _ ih

theorem weight_copies : ∀ {xs : List GrinVar} {vs : List GrinValue}, weight (copies xs vs rhs) ≤ 3 * xs.length + weight rhs
  | [], _ => by simp [copies]
  | _ :: _, [] => by simp only [copies, List.length_cons]; omega
  | x :: xs, v :: vs => by
    have := weight_copies (rhs := rhs) (xs := xs) (vs := vs)
    simp only [copies, weight, items, List.length_cons, List.length_nil]
    omega

variable {P : Program} {L : Level}

theorem inFragment_copies : ∀ {xs : List GrinVar} {vs : List GrinValue} {S}, xs.length = vs.length → Fresh S xs →
    (∀ v ∈ vs, ValueIn S v) → inFragment E (S.add xs) rhs = true →
    inFragment E S (copies xs vs rhs) = true
  | [], [], _, _, _, _, h => h
  | x :: xs, v :: vs, S, length, fresh, fields, h => by
    have chain : copies (x :: xs) (v :: vs) rhs =
      .GrinBind (.«:» x .«[]») (.GrinConstant (.«:» v .«[]»)) (copies xs vs rhs) := rfl
    simp only [Fresh, List.map_cons, List.nodup_cons, List.mem_cons, forall_eq_or_imp] at fresh
    have fresh' : Fresh (S.add [x]) xs := by
      refine ⟨fresh.1.2, fun y member => ?_⟩
      simp only [Scope.add, List.map_cons, List.map_nil, List.mem_append, List.mem_singleton, not_or]
      exact ⟨fun same => fresh.1.1 (List.mem_map.mpr ⟨y, member, same⟩), fresh.2.2 y member⟩
    have rest := inFragment_copies (E := E) (rhs := rhs) (Nat.succ.inj length) fresh'
      (fun w member => (fields w (.tail _ member)).add)
      (inFragment_congr (fun k => by simp [Scope.add, or_left_comm]) h)
    rw [chain, inFragment]
    simp only [inFragment, items, List.all_cons, List.all_nil, Bool.and_true, Bool.and_eq_true, decide_eq_true_eq,
      hasCase, Bool.false_and, Bool.not_false]
    exact ⟨⟨fields v (.head _), by simp [Fresh, fresh.2.1]⟩, rest⟩

/-- The chain gives the binders the values of the fields. -/
theorem exec_copies : ∀ {xs : List GrinVar} {vs : List GrinValue} {S : Scope} {ρ : Rho} {ws},
    xs.length = vs.length → Fresh S xs → (∀ v ∈ vs, ValueIn S v) → values P ρ vs = some ws →
    exec P L ρ (copies xs vs rhs) H = exec P L (ρ.bind xs ws) rhs H
  | [], [], _, _, _, _, _, _, found => by cases found; rfl
  | x :: xs, v :: vs, S, ρ, ws, length, fresh, fields, found => by
    have chain : copies (x :: xs) (v :: vs) rhs =
      .GrinBind (.«:» x .«[]») (.GrinConstant (.«:» v .«[]»)) (copies xs vs rhs) := rfl
    simp only [values] at found
    split at found
    · next w ws first rest =>
      cases found
      simp only [Fresh, List.map_cons, List.nodup_cons, List.mem_cons, forall_eq_or_imp] at fresh
      have one : Fresh S [x] := by simp [Fresh, fresh.2.1]
      have kept : values P (ρ.bind [x] [w]) vs = some ws :=
        (values_fresh one fun u member => fields u (.tail _ member)).trans rest
      rw [chain, exec, exec]
      simp only [items, values, first, Res.andThen, List.length_singleton, ite_true]
      exact exec_copies (Nat.succ.inj length) ⟨fresh.1.2, fresh.2.2⟩ (fun u member => fields u (.tail _ member)) kept
    · simp at found

/-! ## The selected alternative -/

/-- The test `isDataAlt name`. -/
def dataTest (name : Data.Text.Internal.Text) (alternative : GrinAlt) : Bool :=
  match grinAltCon alternative with
  | .GrinDataAlt other _ => nameOf other = nameOf name
  | _ => false

theorem isDataAlt_eq (name : Data.Text.Internal.Text) (alternative : GrinAlt) :
    isDataAlt name (grinAltCon alternative) = boolean (dataTest name alternative) := by
  unfold isDataAlt dataTest
  cases grinAltCon alternative with
  | GrinDataAlt other arity =>
    have := textEq_iff other name
    cases h : Data.Text.«$fEqText$c==» other name <;> simp_all [boolean]
  | _ => rfl

theorem isDefault_eq (con : GrinAltCon) : «$fEqGrinAltCon$c==» con .GrinDefaultAlt = some (boolean (isDefault con)) := by
  cases con <;> rfl

/-- The test for a literal alternative. -/
def literalTest (l : GrinLiteral) (alternative : GrinAlt) : Bool :=
  match grinAltCon alternative with
  | .GrinLitAlt l' => sameLiteral l' l
  | _ => false

theorem isLiteral_eq (compares : comparable (.GrinLitValue l) (grinAltCon alternative) = true) :
    «$fEqGrinAltCon$c==» (grinAltCon alternative) («$WGrinLitAlt» l) = some (boolean (literalTest l alternative)) := by
  revert compares
  unfold literalTest
  cases grinAltCon alternative with
  | GrinLitAlt l' =>
    intro compares
    obtain ⟨answer, eq⟩ := Option.isSome_iff_exists.mp compares
    show «$fEqGrinLiteral$c==» l' l = _
    simp only [sameLiteral, eq]
    cases answer <;> rfl
  | _ => intro; rfl

/-- `find` for a data alternative and for the default alternative gives the
first alternative that matches. A default alternative must be the last. -/
theorem select_data (last : DefaultLast alternatives) (plain : ∀ alternative ∈ alternatives, AltIn E S v alternative)
    (found : ((alternatives.find? (dataTest name)).or (alternatives.find? fun a => isDefault (grinAltCon a))) = some alternative) :
    (isData (grinAltCon alternative) = true ∧
        ((items (grinAltBinders alternative)).length = ws.length →
          select w (.node (.con (nameOf name) 0) ws) alternatives = some (alternative, ws))) ∨
      (isDefault (grinAltCon alternative) = true ∧ grinAltBinders alternative = .«[]» ∧
        select w (.node (.con (nameOf name) 0) ws) alternatives = some (alternative, [])) := by
  induction alternatives with
  | nil => simp at found
  | cons first rest ih =>
    have ih := ih last.2 fun a member => plain a (.tail _ member)
    have firstIn := plain first (.head _)
    obtain ⟨con, xs, rhs⟩ := first
    simp only [List.find?_cons, dataTest] at found ih
    simp only [grinAltCon] at found
    cases con with
    | GrinDefaultAlt =>
      obtain rfl := last.1 rfl
      obtain rfl : xs = .«[]» := firstIn.plain rfl
      simp [isDefault] at found
      subst found
      exact .inr ⟨rfl, rfl, by simp [select, matchAlt, grinAltCon, grinAltBinders, items]⟩
    | GrinLitAlt l => simpa only [select, matchAlt, grinAltCon] using ih found
    | GrinDataAlt other arity =>
      by_cases same : nameOf other = nameOf name
      · simp [same] at found
        subst found
        refine .inl ⟨rfl, fun length => ?_⟩
        simp only [grinAltBinders] at length
        simp [select, matchAlt, grinAltCon, grinAltBinders, length, same]
      · simp only [same, decide_false, isDefault] at found
        have : matchAlt w (.node (.con (nameOf name) 0) ws) (.GrinAlt (.GrinDataAlt other arity) xs rhs) = none := by
          simp [matchAlt, grinAltCon, same]
        simpa only [select, this] using ih found

theorem select_literal (last : DefaultLast alternatives) (plain : ∀ alternative ∈ alternatives, AltIn E S v alternative)
    (found : ((alternatives.find? (literalTest l)).or (alternatives.find? fun a => isDefault (grinAltCon a))) = some alternative) :
    grinAltBinders alternative = .«[]» ∧ select w (.lit l) alternatives = some (alternative, []) := by
  induction alternatives with
  | nil => simp at found
  | cons first rest ih =>
    have ih := ih last.2 fun a member => plain a (.tail _ member)
    have firstIn := plain first (.head _)
    obtain ⟨con, xs, rhs⟩ := first
    simp only [List.find?_cons, literalTest] at found ih
    simp only [grinAltCon] at found
    cases con with
    | GrinDefaultAlt =>
      obtain rfl := last.1 rfl
      obtain rfl : xs = .«[]» := firstIn.plain rfl
      simp [isDefault] at found
      subst found
      exact ⟨rfl, by simp [select, matchAlt, grinAltCon, grinAltBinders, items]⟩
    | GrinDataAlt other arity => simpa only [select, matchAlt, grinAltCon] using ih found
    | GrinLitAlt l' =>
      obtain rfl : xs = .«[]» := firstIn.plain rfl
      cases same : sameLiteral l' l with
      | true =>
        simp [same] at found
        subst found
        exact ⟨rfl, by simp [select, matchAlt, grinAltCon, same]⟩
      | false =>
        simp only [same, isDefault] at found
        simpa [select, matchAlt, grinAltCon, same] using ih found

theorem find_mem {alternatives : List GrinAlt} (found : ((alternatives.find? p).or (alternatives.find? q)) = some alternative) :
    alternative ∈ alternatives := by
  cases first : List.find? p alternatives with
  | some a => simp [first] at found; subst found; exact List.mem_of_find?_eq_some first
  | none => simp [first] at found; exact List.mem_of_find?_eq_some found

end Grin
