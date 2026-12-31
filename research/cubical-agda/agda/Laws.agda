{-# OPTIONS --cubical --erasure --guardedness #-}

-- The laws of the queue. This module has no code that runs.
module Laws where

open import Cubical.Foundations.Prelude hiding (empty; _,_)
open import Cubical.Foundations.Equiv using (_≃_)
open import Cubical.Foundations.Isomorphism using (iso; isoToEquiv)
open import Cubical.Foundations.Univalence using (ua; ua→; ua-gluePath)
open import Queue

private variable
  A : Type

-- Each queue is equal to the queue that has all its elements in `front`.
@0 normal : (q : Queue A) → fromList (toList q) ≡ q
normal (pair front [])         = cong fromList (++-nil front)
normal (pair front (y ∷ back)) = sym (move front y back)
normal (move front y back i) j = hcomp
  (λ k → λ { (i = i0) → move front y back (~ j ∨ ~ k)
           ; (i = i1) → fromList (++-nil elements j)
           ; (j = i0) → fromList (++-nil elements (~ i))
           ; (j = i1) → move front y back (i ∨ ~ k) })
  (fromList (++-nil elements (~ i ∨ j)))
  where elements = front ++ reverse (y ∷ back)

-- Lists and queues are equivalent.
@0 listsAreQueues : (A : Type) → List A ≃ Queue A
listsAreQueues A = isoToEquiv (iso fromList toList normal ++-nil)

-- An implementation of queues: a type and its operations.
record Implementation (A : Type) : Type₁ where
  field
    Carrier : Type
    new     : Carrier
    insert  : A → Carrier → Carrier
    remove  : Carrier → Maybe (A × Carrier)

-- The specification is a list. It is simple, and `insert` is slow.
insertLast : A → List A → List A
insertLast x xs = xs ++ (x ∷ [])

removeFirst : List A → Maybe (A × List A)
removeFirst []       = nothing
removeFirst (x ∷ xs) = just (x , xs)

specification : (A : Type) → Implementation A
specification A = record
  { Carrier = List A ; new = [] ; insert = insertLast ; remove = removeFirst }

twoLists : (A : Type) → Implementation A
twoLists A = record
  { Carrier = Queue A ; new = empty ; insert = enqueue ; remove = dequeue }

-- The queue is equal to its specification. These paths need univalence.
module _ (A : Type) where
  @0 carrier : List A ≡ Queue A
  carrier = ua (listsAreQueues A)

  @0 same : (xs : List A) (q : Queue A) → fromList xs ≡ q → PathP (λ i → carrier i) xs q
  same xs q = ua-gluePath (listsAreQueues A)

  @0 insertSame : PathP (λ i → A → carrier i → carrier i) insertLast enqueue
  insertSame i x = ua→ {e = listsAreQueues A} {B = λ j → carrier j} {f₀ = insertLast x} {f₁ = enqueue x}
    (λ xs → same (insertLast x xs) (enqueue x (fromList xs)) (sym (move xs x []))) i

  @0 removeSame : PathP (λ i → carrier i → Maybe (A × carrier i)) removeFirst dequeue
  removeSame = ua→ {e = listsAreQueues A} {B = λ i → Maybe (A × carrier i)}
    {f₀ = removeFirst} {f₁ = dequeue} step
    where
    step : (xs : List A) →
      PathP (λ i → Maybe (A × carrier i)) (removeFirst xs) (dequeue (fromList xs))
    step []       i = nothing
    step (x ∷ xs) i = just (x , same xs (fromList xs) refl i)

  @0 correct : specification A ≡ twoLists A
  correct i = record
    { Carrier = carrier i ; new = same [] empty refl i ; insert = insertSame i ; remove = removeSame i }

-- Thus each program that uses the operations gives the same result.
@0 sameResult : {B : Type} (program : Implementation A → B) →
             program (specification A) ≡ program (twoLists A)
sameResult {A} program = cong program (correct A)

-- Each property of the specification is also a property of the queue.
@0 transfer : (P : Implementation A → Type) → P (specification A) → P (twoLists A)
transfer {A} P = subst P (correct A)

-- An example of a property: `remove` gives the element that `insert` got first.
module _ (I : Implementation A) where
  open Implementation I

  insertAll : List A → Carrier → Carrier
  insertAll []       q = q
  insertAll (x ∷ xs) q = insertAll xs (insert x q)

  FirstInFirstOut : Type
  FirstInFirstOut = (x : _) (xs : List _) →
    remove (insertAll (x ∷ xs) new) ≡ just (x , insertAll xs new)

@0 specificationOrder : FirstInFirstOut (specification A)
specificationOrder {A} x xs = first xs []
  where
  first : (ys zs : List A) →
    Implementation.remove (specification A) (insertAll (specification A) ys (x ∷ zs))
    ≡ just (x , insertAll (specification A) ys zs)
  first []       zs = refl
  first (y ∷ ys) zs = first ys (zs ++ (y ∷ []))

@0 queueOrder : FirstInFirstOut (twoLists A)
queueOrder = transfer FirstInFirstOut specificationOrder
