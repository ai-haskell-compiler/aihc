{-# OPTIONS --erased-cubical --erasure --guardedness #-}

-- A queue of two lists. This module has the code that runs. All proofs in it
-- are erased.
module Queue where

{-# FOREIGN GHC import qualified Data.Queue.Type #-}

open import Agda.Builtin.List public
open import Agda.Builtin.Maybe public
open import Cubical.Foundations.Prelude using (Type; _≡_; refl; sym; cong; _∙_; ~_)

private variable
  A B : Type

data _×_ (A B : Type) : Type where
  _,_ : A → B → A × B
{-# COMPILE GHC _×_ = data (,) ((,)) #-}

infixr 5 _++_
_++_ : List A → List A → List A
[]       ++ ys = ys
(x ∷ xs) ++ ys = x ∷ (xs ++ ys)

-- `reverseOnto ys xs` is the reverse of `ys`, and then `xs`.
reverseOnto : List A → List A → List A
reverseOnto []       xs = xs
reverseOnto (y ∷ ys) xs = reverseOnto ys (y ∷ xs)

reverse : List A → List A
reverse ys = reverseOnto ys []

@0 ++-nil : (xs : List A) → xs ++ [] ≡ xs
++-nil []       = refl
++-nil (x ∷ xs) = cong (x ∷_) (++-nil xs)

@0 ++-assoc : (xs ys zs : List A) → (xs ++ ys) ++ zs ≡ xs ++ (ys ++ zs)
++-assoc []       ys zs = refl
++-assoc (x ∷ xs) ys zs = cong (x ∷_) (++-assoc xs ys zs)

@0 reverseOnto-++ : (ys xs : List A) → reverseOnto ys xs ≡ reverse ys ++ xs
reverseOnto-++ []       xs = refl
reverseOnto-++ (y ∷ ys) xs =
  reverseOnto-++ ys (y ∷ xs)
  ∙ sym (++-assoc (reverse ys) (y ∷ []) xs)
  ∙ cong (_++ xs) (sym (reverseOnto-++ ys (y ∷ [])))

-- The first element to leave is the head of `front`. The last element that came
-- is the head of `back`. Many pairs are the same queue: a pair is equal to the
-- pair with all elements in `front`.
data Queue (A : Type) : Type where
  pair    : (front back : List A) → Queue A
  @0 move : (front : List A) (y : A) (back : List A) →
            pair front (y ∷ back) ≡ pair (front ++ reverse (y ∷ back)) []
{-# COMPILE GHC Queue = data Data.Queue.Type.Queue (Data.Queue.Type.Pair) #-}

empty : Queue A
empty = pair [] []

fromList : List A → Queue A
fromList xs = pair xs []

-- The proof for `enqueue`: the result does not depend on the position of the
-- elements.
@0 enqueue-move : (x : A) (front : List A) (y : A) (back : List A) →
  pair front (x ∷ y ∷ back) ≡ pair (front ++ reverse (y ∷ back)) (x ∷ [])
enqueue-move x front y back =
  move front x (y ∷ back)
  ∙ cong fromList
      (cong (front ++_) (reverseOnto-++ (y ∷ back) (x ∷ []))
       ∙ sym (++-assoc front (reverse (y ∷ back)) (x ∷ [])))
  ∙ sym (move (front ++ reverse (y ∷ back)) x [])

enqueue : A → Queue A → Queue A
enqueue x (pair front back)     = pair front (x ∷ back)
enqueue x (move front y back i) = enqueue-move x front y back i

uncons : List A → Maybe (A × Queue A)
uncons []       = nothing
uncons (x ∷ xs) = just (x , fromList xs)

dequeue : Queue A → Maybe (A × Queue A)
dequeue (pair (x ∷ front) back)     = just (x , pair front back)
dequeue (pair [] back)              = uncons (reverse back)
dequeue (move (x ∷ front) y back i) = just (x , move front y back i)
dequeue (move [] y back i)          = uncons-dequeue (reverse (y ∷ back)) i
  where
  @0 uncons-dequeue : (xs : List A) → uncons xs ≡ dequeue (fromList xs)
  uncons-dequeue []       = refl
  uncons-dequeue (x ∷ xs) = refl

toList : Queue A → List A
toList (pair front back)     = front ++ reverse back
toList (move front y back i) = ++-nil (front ++ reverse (y ∷ back)) (~ i)

-- Agda writes a Haskell type for each of these functions.
{-# COMPILE GHC empty as empty #-}
{-# COMPILE GHC enqueue as enqueue #-}
{-# COMPILE GHC dequeue as dequeue #-}
{-# COMPILE GHC toList as toList #-}
