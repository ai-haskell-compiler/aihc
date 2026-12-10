{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module GHC.Classes
  ( CTuple0,
    CTuple2,
    CTuple3,
    Eq (..),
    IP (..),
    Ord (..),
    (&&),
    (||),
    not
  )
where

import GHC.Types (Bool (..), Constraint, Ordering (..), Symbol)

-- | The class of the implicit parameter @?x :: a@, which is the
-- constraint @IP "x" a@. The dictionary is the value of the parameter,
-- as for a newtype class in GHC. Do not write instances of this class.
class IP (x :: Symbol) a | x -> a where
  ip :: a

-- | The empty constraint tuple: what @()@ means at kind @Constraint@,
-- as opposed to the unit type @()@ at kind @Type@. A type family whose
-- result kind is @Constraint@ reduces to it when it has nothing to
-- demand, as @Assert 'True _@ does. GHC wires this class in; here it is
-- an ordinary class with no methods and one instance, so that solving it
-- and giving it an empty dictionary need no special cases.
class CTuple0

instance CTuple0

-- | A constraint tuple contains the dictionaries of its components.
type CTuple2 :: Constraint -> Constraint -> Constraint
class (c1, c2) => CTuple2 c1 c2

instance (c1, c2) => CTuple2 c1 c2

type CTuple3 :: Constraint -> Constraint -> Constraint -> Constraint
class (c1, c2, c3) => CTuple3 c1 c2 c3

instance (c1, c2, c3) => CTuple3 c1 c2 c3

class Eq a where
  (==) :: a -> a -> Bool
  (/=) :: a -> a -> Bool
  left == right = not (left /= right)
  left /= right = not (left == right)

infix 4 ==, /=

class (Eq a) => Ord a where
  compare :: a -> a -> Ordering
  (<) :: a -> a -> Bool
  (<=) :: a -> a -> Bool
  (>) :: a -> a -> Bool
  (>=) :: a -> a -> Bool
  max :: a -> a -> a
  min :: a -> a -> a
  compare left right =
    if left == right
      then EQ
      else
        if left <= right
          then LT
          else GT
  left < right =
    case compare left right of
      LT -> True
      _ -> False
  left <= right =
    case compare left right of
      GT -> False
      _ -> True
  left > right =
    case compare left right of
      GT -> True
      _ -> False
  left >= right =
    case compare left right of
      LT -> False
      _ -> True
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

infix 4 <, <=, >, >=

infixr 3 &&

-- | Boolean conjunction, lazy in its second argument.
(&&) :: Bool -> Bool -> Bool
False && _ = False
True && right = right

infixr 2 ||

-- | Boolean disjunction, lazy in its second argument.
(||) :: Bool -> Bool -> Bool
False || right = right
True || _ = True

-- | Boolean negation.
not :: Bool -> Bool
not False = True
not True = False
