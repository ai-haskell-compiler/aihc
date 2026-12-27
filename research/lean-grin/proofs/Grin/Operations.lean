import Grin.Invariant

/-!
# The functions that change an `Env`

`know`, `evaluated`, and `forget` change the claims of the simplifier. Each
theorem says that the function has a result, that the new `Env` is correct, and
which claims it has. The other proofs use only these theorems.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Analysis Fc.Aihc.Grin.Simplify

/-- The parts of the environment that no claim changes. -/
structure SameBase (E env : Env) : Prop where
  unfoldings : envUnfoldings env = envUnfoldings E
  workers : envBoxWorkers env = envBoxWorkers E
  constructors : envConstructors env = envConstructors E

theorem SameBase.trans (h : SameBase E env) (h' : SameBase env env') : SameBase E env' :=
  ⟨h'.unfoldings.trans h.unfoldings, h'.workers.trans h.workers, h'.constructors.trans h.constructors⟩

/-! ## Pointer keys -/

/-- Two equal keys have the same constructor and the same variables. -/
theorem pointerOrder_eq {k k' : PointerKey} (h : pointerOrder k k' = .eq) :
    nameOf (pairValue k).1 = nameOf (pairValue k').1 ∧ (items (pairValue k).2).map key = (items (pairValue k').2).map key := by
  simp only [pointerOrder, pairOrder, Ordering.then_eq_eq, textOrder_eq, listOrder] at h
  refine ⟨h.1, ?_⟩
  have := h.2
  generalize items (pairValue k).2 = xs at this ⊢
  generalize items (pairValue k').2 = ys at this ⊢
  clear h
  induction xs generalizing ys with
  | nil =>
    cases ys with
    | nil => rfl
    | cons => simp [List.compareLex_nil_cons] at this
  | cons x xs ih =>
    cases ys with
    | nil => cases this
    | cons y ys =>
      simp only [List.compareLex_cons_cons, Ordering.then_eq_eq, varOrder_eq] at this
      simp [this.1, ih _ this.2]

theorem traverse_vars (f : GrinValue → Option (GHC.Prim.Base.Maybe GrinVar))
    (each : ∀ v, f v = some (maybe (match v with | .GrinVarValue x => some x | _ => none))) (vs : GHC.Types.«[]» GrinValue) :
    ∃ found, GHC.Internal.Data.Traversable.«listTraverse.loop» GHC.Prim.Base.Maybe GrinValue GrinVar GHC.Internal.Base.«$fApplicativeMaybe» f vs = some (maybe found) ∧
      ∀ xs, found = some xs → items vs = (items xs).map .GrinVarValue := by
  induction vs with
  | «[]» =>
    rw [GHC.Internal.Data.Traversable.«listTraverse.loop».eq_def]
    exact ⟨some .«[]», rfl, by rintro xs ⟨⟩; rfl⟩
  | «:» v rest ih =>
    obtain ⟨found, eq, same⟩ := ih
    rw [GHC.Internal.Data.Traversable.«listTraverse.loop».eq_def]
    dsimp only
    rw [each, eq]
    cases v with
    | GrinVarValue x =>
      cases found with
      | none => exact ⟨none, rfl, by simp⟩
      | some xs => exact ⟨some (.«:» x xs), rfl, by rintro _ ⟨⟩; simp only [items, same xs rfl, List.map_cons]⟩
    | _ => exact ⟨none, rfl, by simp⟩

/-- `pointerKey` always has an answer. The key describes the node. -/
theorem pointerKey_eq (n : GrinNode) : ∃ found, pointerKey n = some (maybe found) ∧ ∀ k, found = some k → n = pointerNode k := by
  obtain ⟨tag, fields⟩ := n
  unfold pointerKey
  cases tag <;> try exact ⟨none, rfl, by simp⟩
  next name missing =>
  dsimp only
  rw [intEq_eq]
  cases zero : missing == 0 with
  | false => exact ⟨none, rfl, by simp⟩
  | true =>
    cases fields with
    | «[]» => exact ⟨none, rfl, by simp⟩
    | «:» v rest =>
      obtain ⟨found, eq, same⟩ := traverse_vars
        (fun a0 => some (match a0 with | .GrinVarValue var => .Just var | _ => .Nothing)) (fun v => by cases v <;> rfl) (.«:» v rest)
      simp only [boolean]
      refine Exists.intro (found.map (.«(,)» name)) ⟨?_, ?_⟩
      · refine (congrArg (Option.bind · _) eq).trans ?_
        cases found <;> rfl
      · intro k one
        obtain ⟨xs, rfl, rfl⟩ := Option.map_eq_some_iff.mp one
        obtain rfl := eq_of_beq zero
        simp only [pointerNode, pairValue, ← same xs rfl, haskell_items]

/-! ## `evaluated` -/

/-- The result of `evaluated x env`. -/
structure Evaluates (x : GrinVar) (env env' : Env) : Prop where
  known : envKnown env' = envKnown env
  evaluated : ∀ k, In (envEvaluated env') k ↔ k = key x ∨ In (envEvaluated env) k
  pointers : envPointers env' = envPointers env
  statics : envStatics env' = envStatics env
  base : SameBase env env'

theorem evaluated_spec (inside : EnvIn env S) (name : key x ∈ S) (space : Space S) :
    ∃ env', evaluated x env = some env' ∧ Evaluates x env env' ∧ EnvIn env' S := by
  obtain ⟨functions, unfoldings, constructors, statics, known, evals, pointers, pointerVars, workers, diverging, offset⟩ := env
  obtain ⟨u, eq, good, has⟩ := inside.evaluatedIn.insert name space
  refine ⟨.Env functions unfoldings constructors statics known u pointers pointerVars workers diverging offset, ?_,
    ⟨rfl, has, rfl, rfl, rfl, rfl, rfl⟩, { inside with evaluatedIn := good }⟩
  exact congrArg (Option.bind · _) eq

/-! ## `know` -/

/-- The result of `know x n env`. -/
structure Knows (x : GrinVar) (n : GrinNode) (env env' : Env) : Prop where
  known : ∀ y, (envKnown env').get varOrder y = if key y = key x then some n else (envKnown env).get varOrder y
  evaluated : envEvaluated env' = envEvaluated env
  pointers : ∀ k y, (envPointers env').get pointerOrder k = some y → (envPointers env).get pointerOrder k = some y ∨
    ∃ k', y = x ∧ n = pointerNode k' ∧ pointerOrder k k' = .eq
  statics : envStatics env' = envStatics env
  base : SameBase env env'
  /-- The number of the pointers. -/
  count : (envPointers env').count ≤ (envPointers env).count + 1

theorem map_count {a : Type} {S : Scope} {map : Data.Map.Internal.Map GrinVar a} (good : GoodMap varOrder map)
    (names : ∀ x v, map.get varOrder x = some v → key x ∈ S) : map.count ≤ S.length := by
  have : map.count = map.toList.length := (Data.Set.Internal.Set.length_toList _).symm
  rw [this]
  exact length_le_of_sorted (cmp := onKeys varOrder) (name := fun p => key p.1) (fun _ _ => varOrder_eq) good.sorted
    fun p member => names p.1 p.2 (find_of_mem good.sorted member)

theorem know_spec (inside : EnvIn env S) (name : key x ∈ S) (fields : ∀ v ∈ items (grinNodeFields n), ValueIn S v)
    (length : (items (grinNodeFields n)).length < limit) (space : Space S) (room : (envPointers env).count + 1 < limit) :
    ∃ env', know x n env = some env' ∧ Knows x n env env' ∧ EnvIn env' S := by
  obtain ⟨functions, unfoldings, constructors, statics, known, evals, pointers, pointerVars, workers, diverging, offset⟩ := env
  have small := map_count inside.knownGood fun x n found => (inside.known x n found).1
  obtain ⟨u, eq, good, _, get⟩ := inside.knownGood.strictInsert (x := x) (v := n) grinVar_orders (by unfold Space at space; omega)
  have knownIn : ∀ y m, u.get varOrder y = some m →
      key y ∈ S ∧ (∀ v ∈ items (grinNodeFields m), ValueIn S v) ∧ (items (grinNodeFields m)).length < limit := by
    intro y m found
    rw [get] at found
    split at found
    · next same => cases found; exact ⟨varOrder_eq.mp same ▸ name, fields, length⟩
    · exact inside.known y m found
  simp only [varOrder_eq] at get
  obtain ⟨found, eq', node⟩ := pointerKey_eq n
  unfold know
  simp only [envKnown] at eq
  simp only [envKnown, eq, Option.bind_some, eq']
  cases found with
  | none =>
    refine ⟨_, rfl, ⟨get, rfl, fun k y found => .inl found, rfl, ⟨rfl, rfl, rfl⟩, Nat.le_succ _⟩, ?_⟩
    exact { inside with knownGood := good, known := knownIn }
  | some k =>
    obtain rfl := node k rfl
    simp only [envPointers] at room
    have member := inside.pointersGood.member (x := k) pointer_orders
    simp only [envPointers] at member
    simp only [maybe, envPointers, member, Option.bind_some, boolean_not]
    cases (pointers.get pointerOrder k).isSome with
    | true =>
      refine ⟨_, rfl, ⟨get, rfl, fun k y found => .inl found, rfl, ⟨rfl, rfl, rfl⟩, Nat.le_succ _⟩, ?_⟩
      exact { inside with knownGood := good, known := knownIn }
    | false =>
      obtain ⟨p, eq₁, good₁, count, get₁⟩ := inside.pointersGood.strictInsert (x := k) (v := x) pointer_orders room
      simp only [envPointers] at eq₁ count get₁
      have names : ∀ y ∈ items (pairValue k).2, key y ∈ S := fun y member =>
        fields (.GrinVarValue y) (by simp only [pointerNode, grinNodeFields, items_haskell]; exact List.mem_map_of_mem member)
      obtain ⟨vars, eq₂, good₂⟩ := foldl_keeps (list := (pairValue k).2) (Keep := fun _ fv => SetIn S fv)
        (f := fun a4 => some fun a5 => GHC.Internal.Base.flip GrinVar Vars Vars
          (fun a2 => some fun a3 => Data.Set.Internal.insert GrinVar «$fOrdGrinVar» a2 a3) a4 a5)
        (fun _ y fv member good => let ⟨u, eq, good', _⟩ := good.insert (names y member) space; ⟨u, eq, good'⟩)
        (state := pointerVars) inside.pointerVars
      obtain ⟨vars', eq₃, good₃, _⟩ := good₂.insert name space
      simp only [eq₁, Option.bind_some, envPointerVars, boolean, Bool.not_false]
      refine ⟨.Env functions unfoldings constructors statics u evals p vars' workers diverging offset, ?_, ⟨get, rfl, ?_, rfl, ⟨rfl, rfl, rfl⟩, count⟩,
        { inside with knownGood := good, known := knownIn, pointersGood := good₁, pointerVars := good₃, pointers := ?_ }⟩
      · refine (congrArg (Option.bind · _) ((congrArg (Option.bind · _) eq₂).trans eq₃)).trans rfl
      · intro k' y found
        simp only [envPointers, get₁] at found ⊢
        split at found
        · next same => cases found; exact .inr ⟨k, rfl, rfl, same⟩
        · exact .inl found
      · intro k' y found
        simp only [envPointers, get₁] at found
        split at found
        · next same =>
          cases found
          refine ⟨name, fun z member => ?_⟩
          have member : key z ∈ (items (pairValue k').2).map key := List.mem_map_of_mem member
          rw [(pointerOrder_eq same).2] at member
          obtain ⟨z', member, same⟩ := List.mem_map.mp member
          exact same ▸ names z' member
        · exact inside.pointers k' y found

/-! ## `forget` -/

/-- The result of `forget xs env`. -/
structure Forgets (xs : List GrinVar) (env env' : Env) : Prop where
  known : ∀ y, (envKnown env').get varOrder y = if ∃ x ∈ xs, key y = key x then none else (envKnown env).get varOrder y
  evaluated : ∀ k, In (envEvaluated env') k → In (envEvaluated env) k
  pointers : ∀ k y, (envPointers env').get pointerOrder k = some y → (envPointers env).get pointerOrder k = some y
  statics : envStatics env' = envStatics env
  base : SameBase env env'
  count : (envPointers env').count ≤ (envPointers env).count

theorem comprehension_eq (list : GHC.Types.«[]» (GHC.Tuple.Tuple2 PointerKey GrinVar)) :
    «forget._list_comp» list = some (haskell ((items list).map fun p => .«:» (pairValue p).2 (pairValue (pairValue p).1).2)) := by
  induction list with
  | «[]» => rw [«forget._list_comp».eq_def]; rfl
  | «:» p rest ih =>
    obtain ⟨⟨name, fields⟩, x⟩ := p
    rw [«forget._list_comp».eq_def]
    simp only [ih, Option.bind_some]
    rfl

theorem concat_eq {a : Type} (lists : GHC.Types.«[]» (GHC.Types.«[]» a)) :
    ∃ list, GHC.Internal.Base.«foldr.go» (GHC.Types.«[]» a) (GHC.Types.«[]» a)
      (fun a1 => some fun a2 => GHC.Internal.Base.«++» a a1 a2) .«[]» lists = some list ∧
      ∀ x ∈ items list, ∃ part ∈ items lists, x ∈ items part := by
  refine ⟨_, foldr_eq (g := fun left right => haskell (items left ++ items right)) (fun x _ y => append_eq x y), ?_⟩
  induction items lists with
  | nil => simp [items]
  | cons part rest ih =>
    simp only [List.foldr_cons, items_haskell, List.mem_append, List.mem_cons, exists_eq_or_imp]
    exact fun x member => member.imp id (ih x)

/-- The pointers and their variables after `forget`. -/
structure Kept (S : Scope) (old new : Data.Map.Internal.Map PointerKey GrinVar) (vars : Vars) : Prop where
  good : GoodMap pointerOrder new
  pointers : ∀ k y, new.get pointerOrder k = some y → old.get pointerOrder k = some y
  count : new.count ≤ old.count
  vars : SetIn S vars

theorem forget_spec {xs : GHC.Types.«[]» GrinVar} (inside : EnvIn env S) (names : ∀ x ∈ items xs, key x ∈ S) (space : Space S)
    (room : (envPointers env).count < limit) :
    ∃ env', forget xs env = some env' ∧ Forgets (items xs) env env' ∧ EnvIn env' S := by
  obtain ⟨functions, unfoldings, constructors, statics, known, evals, pointers, pointerVars, workers, diverging, offset⟩ := env
  obtain ⟨set, eq, setIn, _⟩ := setIn_fromList names space
  obtain ⟨apart, eq₁⟩ := setIn.disjoint inside.pointerVars space
  have small := map_count inside.knownGood fun x n found => (inside.known x n found).1
  simp only [envPointers, envPointerVars, envKnown] at room eq₁ small
  -- The names.
  obtain ⟨known', eq₂, good₂, _, get₂⟩ := foldl_keeps (list := xs)
    (f := fun a4 => some fun a5 => GHC.Internal.Base.flip GrinVar (Data.Map.Internal.Map GrinVar GrinNode) (Data.Map.Internal.Map GrinVar GrinNode)
      (fun a3 => some fun a4 => Data.Map.Internal.«delete.go» GrinVar GrinNode «$fOrdGrinVar» a3 a4) a4 a5)
    (Keep := fun before m => GoodMap varOrder m ∧ m.count ≤ S.length ∧
      ∀ y, m.get varOrder y = if ∃ x ∈ before, key y = key x then none else known.get varOrder y)
    (by
      rintro before x m _ ⟨good, count, get⟩
      obtain ⟨m', eq, good', count', get'⟩ := good.delete (x := x) grinVar_orders (by unfold Space at space; omega)
      refine ⟨m', eq, good', Nat.le_trans count' count, fun y => ?_⟩
      simp only [get', varOrder_eq, get, List.mem_append, List.mem_singleton, or_and_right, exists_or, exists_eq_left]
      by_cases first : key y = key x <;> simp [first])
    (state := known) ⟨inside.knownGood, small, by simp⟩
  -- The evaluated variables.
  obtain ⟨evals', eq₃, good₃, has₃⟩ := inside.evaluatedIn.difference setIn.good space
  simp only [envEvaluated] at eq₃ has₃
  have finish : ∀ {pointers' vars'}, Kept S pointers pointers' vars' → ∃ env',
      some («$WEnv» functions unfoldings constructors statics known' evals' pointers' vars' workers diverging (.«I#» offset)) = some env' ∧
        Forgets (items xs) (.Env functions unfoldings constructors statics known evals pointers pointerVars workers diverging offset) env' ∧
        EnvIn env' S := by
    intro pointers' vars' kept
    refine ⟨_, rfl, ⟨get₂, fun k has => ((has₃ k).mp has).1, kept.pointers, rfl, ⟨rfl, rfl, rfl⟩, kept.count⟩,
      { inside with
        knownGood := good₂, evaluatedIn := good₃, pointersGood := kept.good, pointerVars := kept.vars
        known := fun x n found => ?_
        pointers := fun k y found => inside.pointers k y (kept.pointers k y found) }⟩
    simp only [«$WEnv», envKnown, get₂] at found
    split at found
    · simp at found
    · exact inside.known x n found
  unfold forget
  simp only [eq, Option.bind_some, envPointerVars, envPointers, eq₁, envKnown, envEvaluated, eq₂, eq₃]
  cases apart with
  | true => exact finish ⟨inside.pointersGood, fun _ _ => id, Nat.le_refl _, inside.pointerVars⟩
  | false =>
    -- Remove each pointer that has a name of the list.
    obtain ⟨pointers', eq₄, good₄, count₄, get₄⟩ := inside.pointersGood.filterWithKey
      (keep := fun k y => !set.Has varOrder y && (items (pairValue k).2).all fun x => !set.Has varOrder x)
      (f := fun k => some fun y => match k with
        | .«(,)» _ fields =>
          (Data.Set.Internal.notMember GrinVar «$fOrdGrinVar» y set).bind fun
            | .False => some .False
            | .True => (GHC.Internal.Data.Foldable.all GHC.Types.«[]» GrinVar GHC.Internal.Foldable.«$fFoldable[]»
              fun x => Data.Set.Internal.notMember GrinVar «$fOrdGrinVar» x set).bind fun f => f fields)
      (by
        rintro ⟨⟨name, fields⟩, y⟩ _
        have test : ∀ x, Data.Set.Internal.notMember GrinVar «$fOrdGrinVar» x set = some (boolean (!set.Has varOrder x)) := fun x => by
          simp only [Data.Set.Internal.notMember, setIn.good.member grinVar_orders, Option.bind_some, boolean_not]
        simp only [Option.bind_some, test, pairValue]
        cases set.Has varOrder y
        · rw [show boolean (!false) = .True from rfl, Bool.not_false, Bool.true_and]
          exact all_eq (q := fun x => !set.Has varOrder x) fun _ _ => rfl
        · rfl)
      (by
        intro k k' y same
        have fields := (pointerOrder_eq same).2
        congr 1
        generalize items (pairValue k).2 = xs at fields
        generalize items (pairValue k').2 = ys at fields
        induction xs generalizing ys with
        | nil => cases ys <;> simp_all
        | cons x xs ih =>
          cases ys with
          | nil => simp at fields
          | cons y ys =>
            simp only [List.map_cons, List.cons.injEq] at fields
            have : set.Has varOrder x = set.Has varOrder y := has_congr (varOrder_eq.mpr fields.1)
            simp only [List.all_cons, this, ih _ fields.2])
      room
    obtain ⟨list, eq₅, same₅⟩ := toAscList_eq (t := pointers')
    obtain ⟨names', eq₆, parts⟩ := concat_eq (haskell ((items list).map fun p => .«:» (pairValue p).2 (pairValue (pairValue p).1).2))
    have old : ∀ k y, pointers'.get pointerOrder k = some y → pointers.get pointerOrder k = some y := by
      intro k y found
      rw [get₄] at found
      exact (Option.filter_eq_some_iff.mp found).1
    obtain ⟨vars', eq₇, vars, _⟩ := setIn_fromList (list := names') (S := S) (by
      intro x member
      obtain ⟨part, member', member⟩ := parts x member
      rw [items_haskell] at member'
      obtain ⟨p, inList, rfl⟩ := List.mem_map.mp member'
      have pair : pairValue p ∈ pointers'.toList := same₅ ▸ List.mem_map_of_mem inList
      obtain ⟨name, fields⟩ := inside.pointers _ _ (old _ _ (find_of_mem good₄.sorted pair))
      simp only [items, List.mem_cons] at member
      rcases member with rfl | member
      · exact name
      · exact fields x member) space
    simp only [boolean]
    refine Exists.elim (finish ⟨good₄, old, count₄, vars⟩) fun env' h => ⟨env', Eq.trans ?_ h.1, h.2⟩
    refine bind_eq (x := .«(,)» pointers' vars') ?_ rfl
    exact bind_eq eq₄ (bind_eq (bind_eq eq₅ (comprehension_eq list)) (bind_eq eq₆ (bind_eq eq₇ rfl)))

end Grin
