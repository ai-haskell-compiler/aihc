import Fc.Data.Map.Strict.Internal
import Grin.Containers.Stack

/-!
# The search trees of `Data.Map`

A map is a set of pairs. `toSet` makes the set. The code that joins trees is the
same in `Data.Map` and in `Data.Set`: first the function of `Data.Map` and then
`toSet` is equal to first `toSet` and then the function of `Data.Set`. Thus the
theorems about the trees of `Data.Set` are also about maps.
-/

namespace Fc
open Data.Map.Internal GHC.Types Containers

variable {k a : Type}
abbrev SetOf (a : Type) := Data.Set.Internal.Set a

/-- The pairs of a map, as a set with the same form. -/
def Data.Map.Internal.Map.toSet : Map k a → SetOf (k × a)
  | Tip => .Tip
  | Bin s x y l r => .Bin s (x, y) l.toSet r.toSet

def Data.Map.Internal.Stack.toSet : Stack k a → Data.Set.Internal.Stack (k × a)
  | Nada => .Nada
  | Push x y l rest => .Push (x, y) l.toSet rest.toSet

/-! The two modules have a copy of each small function. -/

theorem delta_eq : Data.Set.Internal.delta = delta := rfl
theorem ratio_eq : Data.Set.Internal.ratio = ratio := rfl
theorem size_toSet (t : Map k a) : Data.Set.Internal.size (k × a) t.toSet = size k a t := by cases t <;> rfl
theorem node_toSet : (Data.Map.Internal.«$WBin» k a s x y l r).toSet = Data.Set.Internal.«$WBin» (k × a) s (x, y) l.toSet r.toSet := by
  cases s; rfl

/-- Compare two functions with the same tests. -/
macro "same_tests" : tactic => `(tactic| (
  simp only [Map.toSet, size_toSet, delta_eq, ratio_eq]
  (repeat' split) <;> simp_all [node_toSet, Map.toSet]))

theorem balanceL_toSet {l r : Map k a} :
    (balanceL k a x y l r).map Map.toSet = Data.Set.Internal.balanceL (k × a) (x, y) l.toSet r.toSet := by
  rcases l with ⟨ls, _, _, _ | _, _ | _⟩ | _ <;> rcases r with ⟨rs, _, _, _, _⟩ | _ <;>
    simp only [balanceL, balanceL_, Data.Set.Internal.balanceL, Data.Set.Internal.balanceL_] <;> same_tests

theorem balanceR_toSet {l r : Map k a} :
    (balanceR k a x y l r).map Map.toSet = Data.Set.Internal.balanceR (k × a) (x, y) l.toSet r.toSet := by
  rcases r with ⟨ls, _, _, _ | _, _ | _⟩ | _ <;> rcases l with ⟨rs, _, _, _, _⟩ | _ <;>
    simp only [balanceR, balanceR_, Data.Set.Internal.balanceR, Data.Set.Internal.balanceR_] <;> same_tests

theorem singleton_toSet : (singleton k a x y).toSet = Data.Set.Internal.singleton (k × a) (x, y) := rfl

/-- `toSet` after two steps. The second step uses the tree from the first step. -/
theorem bind_toSet {first : Option (Map k a)} {first' : Option (SetOf (k × a))} {next : Map k a → Option (Map k a)}
    {next' : SetOf (k × a) → Option (SetOf (k × a))} (h : first.map Map.toSet = first')
    (h' : ∀ t, (next t).map Map.toSet = next' t.toSet) : (first.bind next).map Map.toSet = first'.bind next' := by
  subst h; cases first with
  | none => rfl
  | some t => exact h' t

theorem insertMax_toSet {t : Map k a} :
    (insertMax k a x y t).map Map.toSet = Data.Set.Internal.insertMax (k × a) (x, y) t.toSet := by
  induction t with
  | Tip => rw [insertMax.eq_def, Data.Set.Internal.insertMax.eq_def]; rfl
  | Bin s z w l r _ ih =>
    rw [insertMax.eq_def, Data.Set.Internal.insertMax.eq_def]
    exact bind_toSet ih fun _ => balanceR_toSet

theorem insertMin_toSet {t : Map k a} :
    (insertMin k a x y t).map Map.toSet = Data.Set.Internal.insertMin (k × a) (x, y) t.toSet := by
  induction t with
  | Tip => rw [insertMin.eq_def, Data.Set.Internal.insertMin.eq_def]; rfl
  | Bin s z w l r ih _ =>
    rw [insertMin.eq_def, Data.Set.Internal.insertMin.eq_def]
    exact bind_toSet ih fun _ => balanceL_toSet

/-- Do a case for the result of a test that the two functions have. -/
macro "same_test" : tactic => `(tactic| (split <;> rename_i result <;> simp only [result]))

theorem linkL__toSet {l r : Map k a} :
    (linkL_ k a x y l n r).map Map.toSet = Data.Set.Internal.linkL_ (k × a) (x, y) l.toSet n r.toSet := by
  induction l with
  | Tip => rw [linkL_.eq_def, Data.Set.Internal.linkL_.eq_def]; simp [Map.toSet, node_toSet]
  | Bin s z w ll lr _ ih =>
    rw [linkL_.eq_def, Data.Set.Internal.linkL_.eq_def]
    simp only [Map.toSet, delta_eq]
    same_test
    · exact bind_toSet ih fun _ => balanceR_toSet
    · simp [node_toSet, Map.toSet]

theorem linkR__toSet {l r : Map k a} :
    (linkR_ k a x y n l r).map Map.toSet = Data.Set.Internal.linkR_ (k × a) (x, y) n l.toSet r.toSet := by
  induction r with
  | Tip => rw [linkR_.eq_def, Data.Set.Internal.linkR_.eq_def]; simp [Map.toSet, node_toSet]
  | Bin s z w rl rr ih _ =>
    rw [linkR_.eq_def, Data.Set.Internal.linkR_.eq_def]
    simp only [Map.toSet, delta_eq]
    same_test
    · exact bind_toSet ih fun _ => balanceL_toSet
    · simp [node_toSet, Map.toSet]

theorem linkL_toSet {l r : Map k a} :
    (linkL k a x y l r).map Map.toSet = Data.Set.Internal.linkL (k × a) (x, y) l.toSet r.toSet := by
  cases r with
  | Tip => exact insertMax_toSet
  | Bin => exact linkL__toSet (r := .Bin ..)

theorem link_toSet {l r : Map k a} :
    (link k a x y l r).map Map.toSet = Data.Set.Internal.link (k × a) (x, y) l.toSet r.toSet := by
  cases l with
  | Tip => exact insertMin_toSet
  | Bin =>
    cases r with
    | Tip => exact insertMax_toSet (t := .Bin ..)
    | Bin =>
      simp only [link, Data.Set.Internal.link, Map.toSet, delta_eq]
      same_test
      · exact bind_toSet (linkR__toSet (l := .Bin ..)) fun _ => balanceL_toSet
      · same_test
        · exact bind_toSet (linkL__toSet (r := .Bin ..)) fun _ => balanceR_toSet
        · simp [node_toSet, Map.toSet]

def MaxView.toSet : MaxView k a → Utils.Containers.Internal.Strict.StrictPair (k × a) (SetOf (k × a))
  | .MaxView x y t => .«:*:» (x, y) t.toSet
def MinView.toSet : MinView k a → Utils.Containers.Internal.Strict.StrictPair (k × a) (SetOf (k × a))
  | .MinView x y t => .«:*:» (x, y) t.toSet

theorem maxViewSure_toSet {l r : Map k a} :
    (maxViewSure k a x y l r).map MaxView.toSet = Data.Set.Internal.«maxViewSure.go» (k × a) (x, y) l.toSet r.toSet := by
  induction r generalizing x y l with
  | Tip => rw [maxViewSure.eq_def, Data.Set.Internal.«maxViewSure.go».eq_def]; rfl
  | Bin s z w rl rr _ ih =>
    rw [maxViewSure.eq_def, Data.Set.Internal.«maxViewSure.go».eq_def]
    simp only [Map.toSet, ← ih]
    cases maxViewSure k a z w rl rr with
    | none => rfl
    | some view =>
      cases view
      simp only [Option.bind_some, Option.map_some, MaxView.toSet, ← balanceL_toSet]
      cases balanceL k a x y l _ <;> rfl

theorem minViewSure_toSet {l r : Map k a} :
    (minViewSure k a x y l r).map MinView.toSet = Data.Set.Internal.«minViewSure.go» (k × a) (x, y) l.toSet r.toSet := by
  induction l generalizing x y r with
  | Tip => rw [minViewSure.eq_def, Data.Set.Internal.«minViewSure.go».eq_def]; rfl
  | Bin s z w ll lr ih _ =>
    rw [minViewSure.eq_def, Data.Set.Internal.«minViewSure.go».eq_def]
    simp only [Map.toSet, ← ih]
    cases minViewSure k a z w ll lr with
    | none => rfl
    | some view =>
      cases view
      simp only [Option.bind_some, Option.map_some, MinView.toSet, ← balanceR_toSet]
      cases balanceR k a x y _ r <;> rfl

theorem glue_toSet {l r : Map k a} : (glue k a l r).map Map.toSet = Data.Set.Internal.glue (k × a) l.toSet r.toSet := by
  cases l with
  | Tip => rfl
  | Bin _ x y ll lr =>
    cases r with
    | Tip => rfl
    | Bin _ z w rl rr =>
      simp only [glue, Data.Set.Internal.glue, Map.toSet, ← maxViewSure_toSet, ← minViewSure_toSet]
      same_test
      · cases maxViewSure k a x y ll lr with
        | none => rfl
        | some view => cases view; simp [MaxView.toSet, node_toSet, Map.toSet]
      · cases minViewSure k a z w rl rr with
        | none => rfl
        | some view => cases view; simp [MinView.toSet, node_toSet, Map.toSet]

theorem link2L__toSet {l r : Map k a} :
    (link2L_ k a l n r).map Map.toSet = Data.Set.Internal.link2L_ (k × a) l.toSet n r.toSet := by
  induction l with
  | Tip => rw [link2L_.eq_def, Data.Set.Internal.link2L_.eq_def]; rfl
  | Bin s z w ll lr _ ih =>
    rw [link2L_.eq_def, Data.Set.Internal.link2L_.eq_def]
    simp only [Map.toSet, delta_eq]
    same_test
    · exact bind_toSet ih fun _ => balanceR_toSet
    · exact glue_toSet (l := .Bin ..)

theorem link2R__toSet {l r : Map k a} :
    (link2R_ k a n l r).map Map.toSet = Data.Set.Internal.link2R_ (k × a) n l.toSet r.toSet := by
  induction r with
  | Tip => rw [link2R_.eq_def, Data.Set.Internal.link2R_.eq_def]; rfl
  | Bin s z w rl rr ih _ =>
    rw [link2R_.eq_def, Data.Set.Internal.link2R_.eq_def]
    simp only [Map.toSet, delta_eq]
    same_test
    · exact bind_toSet ih fun _ => balanceL_toSet
    · exact glue_toSet (r := .Bin ..)

theorem link2_toSet {l r : Map k a} : (link2 k a l r).map Map.toSet = Data.Set.Internal.link2 (k × a) l.toSet r.toSet := by
  cases l with
  | Tip => rfl
  | Bin =>
    cases r with
    | Tip => rfl
    | Bin =>
      simp only [link2, Data.Set.Internal.link2, Map.toSet, delta_eq]
      same_test
      · exact bind_toSet (link2R__toSet (l := .Bin ..)) fun _ => balanceL_toSet
      · same_test
        · exact bind_toSet (link2L__toSet (r := .Bin ..)) fun _ => balanceR_toSet
        · exact glue_toSet (l := .Bin ..) (r := .Bin ..)

/-! ## The stack of `fromList` -/

theorem ascLinkTop_toSet {stack : Stack k a} {t : Map k a} :
    (ascLinkTop k a stack n t x y).map Stack.toSet = Data.Set.Internal.ascLinkTop (k × a) stack.toSet n t.toSet (x, y) := by
  induction stack generalizing n t with
  | Nada => rw [ascLinkTop.eq_def, Data.Set.Internal.ascLinkTop.eq_def]; rfl
  | Push z w l rest ih =>
    rw [ascLinkTop.eq_def, Data.Set.Internal.ascLinkTop.eq_def]
    cases l with
    | Tip => rfl
    | Bin s _ _ ll lr =>
      simp only [Stack.toSet, Map.toSet]
      same_test
      · rw [ih, node_toSet]; rfl
      · rfl

theorem ascLinkAll_toSet {stack : Stack k a} :
    (ascLinkAll k a stack).map Map.toSet = Data.Set.Internal.ascLinkAll (k × a) stack.toSet := by
  simp only [ascLinkAll, Data.Set.Internal.ascLinkAll]
  rw [show (Data.Set.Internal.Set.Tip : SetOf (k × a)) = (Map.Tip : Map k a).toSet from rfl]
  generalize (Map.Tip : Map k a) = t
  induction stack generalizing t with
  | Nada => rw [«foldl'Stack.go».eq_def, Data.Set.Internal.«foldl'Stack.go».eq_def]; rfl
  | Push z w l rest ih =>
    rw [«foldl'Stack.go».eq_def, Data.Set.Internal.«foldl'Stack.go».eq_def]
    exact bind_toSet linkL_toSet fun _ => ih _
end Fc
