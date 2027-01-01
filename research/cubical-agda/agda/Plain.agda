{-# OPTIONS --without-K --safe #-}

-- The same queue with plain proofs. It has no constructor of paths, and it
-- needs no cubical types and no library. The specification is `toList`.
module Plain where

open import Agda.Builtin.Equality
open import Agda.Builtin.List
open import Agda.Builtin.Maybe

private variable
  A B : Set

data _×_ (A B : Set) : Set where
  _,_ : A → B → A × B

infixr 5 _++_
_++_ : List A → List A → List A
[]       ++ ys = ys
(x ∷ xs) ++ ys = x ∷ (xs ++ ys)

reverseOnto : List A → List A → List A
reverseOnto []       xs = xs
reverseOnto (y ∷ ys) xs = reverseOnto ys (y ∷ xs)

reverse : List A → List A
reverse ys = reverseOnto ys []

data Queue (A : Set) : Set where
  pair : (front back : List A) → Queue A

empty : Queue A
empty = pair [] []

fromList : List A → Queue A
fromList xs = pair xs []

enqueue : A → Queue A → Queue A
enqueue x (pair front back) = pair front (x ∷ back)

uncons : List A → Maybe (A × Queue A)
uncons []       = nothing
uncons (x ∷ xs) = just (x , fromList xs)

dequeue : Queue A → Maybe (A × Queue A)
dequeue (pair (x ∷ front) back) = just (x , pair front back)
dequeue (pair [] back)          = uncons (reverse back)

toList : Queue A → List A
toList (pair front back) = front ++ reverse back

-- The specification and the laws.
insertLast : A → List A → List A
insertLast x xs = xs ++ (x ∷ [])

removeFirst : List A → Maybe (A × List A)
removeFirst []       = nothing
removeFirst (x ∷ xs) = just (x , xs)

contents : Maybe (A × Queue A) → Maybe (A × List A)
contents nothing        = nothing
contents (just (x , q)) = just (x , toList q)

sym : {x y : A} → x ≡ y → y ≡ x
sym refl = refl

trans : {x y z : A} → x ≡ y → y ≡ z → x ≡ z
trans refl p = p

cong : (f : A → B) {x y : A} → x ≡ y → f x ≡ f y
cong f refl = refl

++-nil : (xs : List A) → xs ++ [] ≡ xs
++-nil []       = refl
++-nil (x ∷ xs) = cong (x ∷_) (++-nil xs)

++-assoc : (xs ys zs : List A) → (xs ++ ys) ++ zs ≡ xs ++ (ys ++ zs)
++-assoc []       ys zs = refl
++-assoc (x ∷ xs) ys zs = cong (x ∷_) (++-assoc xs ys zs)

reverseOnto-++ : (ys xs : List A) → reverseOnto ys xs ≡ reverse ys ++ xs
reverseOnto-++ []       xs = refl
reverseOnto-++ (y ∷ ys) xs =
  trans (reverseOnto-++ ys (y ∷ xs))
    (trans (sym (++-assoc (reverse ys) (y ∷ []) xs))
      (cong (_++ xs) (sym (reverseOnto-++ ys (y ∷ [])))))

emptyLaw : toList {A} empty ≡ []
emptyLaw = refl

enqueueLaw : (x : A) (q : Queue A) → toList (enqueue x q) ≡ insertLast x (toList q)
enqueueLaw x (pair front back) =
  trans (cong (front ++_) (reverseOnto-++ back (x ∷ [])))
    (sym (++-assoc front (reverse back) (x ∷ [])))

dequeueLaw : (q : Queue A) → contents (dequeue q) ≡ removeFirst (toList q)
dequeueLaw (pair (x ∷ front) back) = refl
dequeueLaw (pair [] back)          = unconsLaw (reverse back)
  where
  unconsLaw : (xs : List A) → contents (uncons xs) ≡ removeFirst xs
  unconsLaw []       = refl
  unconsLaw (x ∷ xs) = cong (λ ys → just (x , ys)) (++-nil xs)

-- Each sequence of operations removes the same elements.
data Operation (A : Set) : Set where
  insert : A → Operation A
  remove : Operation A

runList : List (Operation A) → List A → List (Maybe A)
runList []                xs       = []
runList (insert x ∷ ops)  xs       = runList ops (insertLast x xs)
runList (remove ∷ ops)    []       = nothing ∷ runList ops []
runList (remove ∷ ops)    (x ∷ xs) = just x ∷ runList ops xs

run : List (Operation A) → Queue A → List (Maybe A)
runResult : List (Operation A) → Queue A → Maybe (A × Queue A) → List (Maybe A)
run []               q = []
run (insert x ∷ ops) q = run ops (enqueue x q)
run (remove ∷ ops)   q = runResult ops q (dequeue q)
runResult ops q nothing         = nothing ∷ run ops q
runResult ops q (just (x , q')) = just x ∷ run ops q'

sameResult : (ops : List (Operation A)) (q : Queue A) → run ops q ≡ runList ops (toList q)
sameResult []               q = refl
sameResult (insert x ∷ ops) q =
  trans (sameResult ops (enqueue x q)) (cong (runList ops) (enqueueLaw x q))
sameResult (remove ∷ ops)   q = step (dequeue q) (toList q) refl (dequeueLaw q)
  where
  step : (r : Maybe (_ × Queue _)) (xs : List _) → toList q ≡ xs → contents r ≡ removeFirst xs →
         runResult ops q r ≡ runList (remove ∷ ops) xs
  step nothing         []       p refl = cong (nothing ∷_) (trans (sameResult ops q) (cong (runList ops) p))
  step (just (x , q')) (y ∷ ys) p refl = cong (just x ∷_) (sameResult ops q')
