import Grin.Containers.Tree

/-!
# The stack of `fromList`

While the input of `fromList` is sorted, the function does not search. It keeps
a stack of complete trees, and each tree is larger than all trees above it
together. These theorems give the elements of the stack, and they show that the
trees fit together.
-/

namespace Fc
open Data.Set.Internal GHC.Types Containers

namespace Data.Set.Internal.Stack
variable {a : Type}

/-- The elements from left to right. The top of the stack has the largest. -/
def toList : Stack a → List a
  | Nada => []
  | Push x l rest => rest.toList ++ (l.toList ++ [x])

/-- A complete tree has this number of elements. -/
def Complete (n : Nat) : Prop := ∃ k, n + 1 = 2 ^ k

/-- Each tree has `least` elements or more, and it is larger than all trees above
it together. -/
def Rising (least : Nat) : Stack a → Prop
  | Nada => True
  | Push _ l rest => l.Valid ∧ Complete l.count ∧ least ≤ l.count ∧ rest.Rising (2 * l.count + 1)

theorem Complete.next (hm : Complete m) (hn : Complete n) (less : m < n) : 2 * m + 1 ≤ n := by
  obtain ⟨j, hj⟩ := hm
  obtain ⟨k, hk⟩ := hn
  have : j < k := (Nat.pow_lt_pow_iff_right (by decide : 1 < 2)).mp (by omega)
  have := Nat.pow_le_pow_right (by decide : 0 < 2) this
  rw [Nat.pow_succ] at this
  omega

theorem Complete.double (h : Complete n) : Complete (n + n + 1) := by
  obtain ⟨k, hk⟩ := h
  exact ⟨k + 1, by rw [Nat.pow_succ]; omega⟩

theorem Rising.weaken : {stack : Stack a} → stack.Rising m → n ≤ m → stack.Rising n
  | Nada, _, _ => trivial
  | Push .., ⟨valid, complete, least, rest⟩, h => ⟨valid, complete, Nat.le_trans h least, rest⟩

end Data.Set.Internal.Stack
open Data.Set.Internal

/-- The operation gives a rising stack with these elements. -/
def BuildsStack (result : Option (Stack a)) (elements : List a) : Prop :=
  ∃ s, result = some s ∧ s.Rising 0 ∧ s.toList = elements

theorem ascLinkTop_builds {stack : Stack a} (valid : t.Valid) (complete : Stack.Complete t.count) (some : 1 ≤ t.count)
    (rising : stack.Rising t.count) (small : stack.toList.length + t.count + 1 < limit) :
    BuildsStack (ascLinkTop a stack (.«I#» (int t.count)) t x) (stack.toList ++ (t.toList ++ [x])) := by
  induction stack generalizing t with
  | Nada => rw [ascLinkTop.eq_def]; exact ⟨_, rfl, ⟨valid, complete, Nat.zero_le _, trivial⟩, rfl⟩
  | Push y l rest ih =>
    obtain ⟨validL, completeL, least, higher⟩ := rising
    simp only [Stack.toList, List.length_append, Set.length_toList, List.length_singleton, limit] at small
    rw [ascLinkTop.eq_def]
    cases l with
    | Tip => simp only [Set.count] at least; omega
    | Bin s z ll lr =>
      dsimp only
      have size := validL.1
      subst size
      calculate; counts
      simp only [Set.count] at small least
      simp (disch := omega) only [int_inj]
      split <;> simp only [test_true, test_false] at *
      · next same =>
        have step := ih (t := .Bin (int (ll.count + lr.count + 1 + t.count + 1)) y (.Bin _ z ll lr) t)
          ⟨rfl, by simp only [Set.Balanced, Set.count]; omega, validL, valid⟩
          (by simp only [Set.count, same]; exact complete.double) (by simp [Set.count])
          (higher.weaken (by simp only [Set.count]; omega))
          (by simp only [Set.count, limit]; omega)
        simp only [Set.count] at step
        simpa [Stack.toList, Set.toList] using step
      · exact ⟨_, rfl, ⟨valid, complete, Nat.zero_le _, validL, completeL,
          complete.next completeL (by simp only [Set.count]; omega), higher⟩, rfl⟩

theorem ascLinkAll_builds {stack : Stack a} (rising : stack.Rising 0) (small : stack.toList.length < limit) :
    Builds (ascLinkAll a stack) stack.toList := by
  suffices all : ∀ (stack : Stack a) (t : Set a), t.Valid → stack.Rising t.count → stack.toList.length + t.count < limit →
      Builds («foldl'Stack.go» (Set a) a
        (fun a0 => some (fun a1 => some (fun a2 => (fun (r : Set a) (x : a) (l : Set a) => linkL a x l r) a0 a1 a2))) t stack)
        (stack.toList ++ t.toList) by
    have := all stack .Tip trivial rising small
    simpa [Set.toList, ascLinkAll] using this
  intro stack
  induction stack with
  | Nada => intro t valid _ _; rw [«foldl'Stack.go».eq_def]; exact ⟨t, rfl, valid, rfl⟩
  | Push y l rest ih =>
    intro t valid rising small
    obtain ⟨validL, completeL, least, higher⟩ := rising
    simp only [Stack.toList, List.length_append, Set.length_toList, List.length_singleton, limit] at small
    rw [«foldl'Stack.go».eq_def]
    simp only [Option.bind_some]
    take linkL_builds (x := y) validL valid (by omega) (by simp only [limit]; omega) with v valid' elements count
    have := ih v valid' (higher.weaken (by omega)) (by simp only [limit]; omega)
    simpa [Stack.toList, elements] using this
end Fc
