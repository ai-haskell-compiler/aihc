{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoStarIsType #-}

-- | Type-level natural numbers.
--
-- GHC declares these in @GHC.Internal.TypeNats@ and re-exports them here.
-- @aihc-internal@ depends on @aihc-base@ rather than the other way round,
-- so the declarations live here and the internal module re-exports them.
--
-- @withKnownNat@ uses @WithDict@ to construct the dictionary.
-- An aihc dictionary contains a constructor around its fields.
module GHC.Internal.TypeNats
  ( Natural,
    Nat,
    KnownNat,
    SomeNat (..),
    someNatVal,
    sameNat,
    natSing,
    natVal,
    natVal',
    SNat,
    pattern SNat,
    fromSNat,
    withSomeSNat,
    withKnownNat,
    type (<=),
    type (<=?),
    cmpNat,
    CmpNat,
    type (+),
    type (-),
    type (*),
    type (^),
    Div,
    Mod,
    Log2,
  )
where

import Data.Proxy (Proxy (..))
import Data.Type.Equality (TestEquality (..), (:~:) (..))
import GHC.Internal.Data.Type.Ord (OrderingI (..), type (<=), type (<=?))
import GHC.Internal.Base (Maybe (..), (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.OrderingI (unsafeOrderingI)
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Magic.Dict (withDict)
import GHC.Internal.Bignum.Natural (Natural)
import GHC.Prim (Proxy#)
import GHC.Types (Any, Constraint, Ordering, Type)
import GHC.Internal.Unsafe.Coerce (unsafeCoerce)

-- | The kind of type-level natural literals. GHC makes this a synonym for
-- the value type, so that @natVal@ can return one.
type Nat = Natural

-- | A type-level natural whose value is known.
--
-- GHC gives the method the name @natSing@ and the type @SNat n@. Here the
-- method is the value itself: the compiler builds this dictionary
-- directly, and a singleton wrapper around the value would cost it a
-- coercion for nothing. The function 'natSing' gives the singleton.
type KnownNat :: Nat -> Constraint
class KnownNat n where
  knownNatValue :: Natural

-- | The singleton for a known type-level natural.
natSing :: forall n. (KnownNat n) => SNat n
natSing = UnsafeSNat (knownNatValue @n)

-- | The value of a known type-level natural.
natVal :: forall n proxy. (KnownNat n) => proxy n -> Natural
natVal _ = knownNatValue @n

-- | The value of a known type-level natural, through an unlifted proxy.
natVal' :: forall n. (KnownNat n) => Proxy# n -> Natural
natVal' _ = knownNatValue @n

-- | Comparison of two type-level naturals. The solver computes it.
type CmpNat :: Nat -> Nat -> Ordering
type family CmpNat a b

-- The arithmetic families, which the solver computes when both arguments
-- are literals. Subtraction is partial, as it is in GHC: an application
-- that would go below zero stays stuck.
-- | The sum of two type-level naturals.
-- The compiler computes it for two literals.
type family (+) (a :: Nat) (b :: Nat) :: Nat

-- | The difference of two type-level naturals.
-- The compiler computes it for two literals if the first is not less
-- than the second. Otherwise it is stuck.
type family (-) (a :: Nat) (b :: Nat) :: Nat

-- | The product of two type-level naturals.
-- The compiler computes it for two literals.
type family (*) (a :: Nat) (b :: Nat) :: Nat

-- | The first type-level natural to the power of the second.
-- The compiler computes it for two literals if the exponent is not
-- more than 10000. Otherwise it is stuck.
type family (^) (a :: Nat) (b :: Nat) :: Nat

-- | Integer division of two type-level naturals, rounded down.
-- The compiler computes it for two literals if the divisor is not zero.
-- Otherwise it is stuck.
type Div :: Nat -> Nat -> Nat
type family Div a b

-- | The remainder of integer division of two type-level naturals.
-- The compiler computes it for two literals if the divisor is not zero.
-- Otherwise it is stuck.
type Mod :: Nat -> Nat -> Nat
type family Mod a b

-- | The base 2 logarithm of a type-level natural, rounded down.
-- The compiler computes it for a literal that is more than zero.
-- Otherwise it is stuck.
type Log2 :: Nat -> Nat
type family Log2 a

infixl 6 +, -

infixl 7 *, `Div`, `Mod`

infixr 8 ^

-- | A singleton for a known type-level natural.
type SNat :: Nat -> Type
newtype SNat n = UnsafeSNat Natural

-- | Match a singleton and get its dictionary, or build a singleton from a
-- dictionary.
pattern SNat :: forall n. () => (KnownNat n) => SNat n
pattern SNat <- (knownNatInstance -> KnownNatInstance)
  where
    SNat = natSing

{-# COMPLETE SNat #-}

-- | The evidence that the pattern 'SNat' gives.
data KnownNatInstance (n :: Nat) where
  KnownNatInstance :: (KnownNat n) => KnownNatInstance n

knownNatInstance :: SNat n -> KnownNatInstance n
knownNatInstance singleton = withKnownNat singleton KnownNatInstance

-- | The value a singleton stands for.
fromSNat :: SNat n -> Natural
fromSNat (UnsafeSNat value) = value

instance Eq (SNat a) where
  left == right = fromSNat left == fromSNat right

instance Ord (SNat a) where
  compare left right = compare (fromSNat left) (fromSNat right)

-- | GHC shows a singleton with a visible type application.
instance Show (SNat a) where
  showsPrec precedence singleton =
    showParen (precedence > 10) (showString "SNat @" . showsPrec 11 (fromSNat singleton))

-- | Equal values give equal type indices.
instance TestEquality SNat where
  testEquality left right =
    case fromSNat left == fromSNat right of
      True -> Just (unsafeCoerce Refl)
      False -> Nothing

-- | Compare two type-level naturals. The result proves the ordering.
cmpNat :: forall a b proxy1 proxy2. (KnownNat a, KnownNat b) => proxy1 a -> proxy2 b -> OrderingI a b
cmpNat left right = unsafeOrderingI (compare (natVal left) (natVal right))

-- | Supply a singleton for a runtime natural number.
-- Keep the type index private to each call.
{-# NOINLINE withSomeSNat #-}
withSomeSNat :: Natural -> (forall n. SNat n -> r) -> r
withSomeSNat value continuation = continuation (UnsafeSNat value :: SNat Any)

-- | Supply the dictionary for a singleton natural number.
withKnownNat :: forall n r. SNat n -> ((KnownNat n) => r) -> r
withKnownNat (UnsafeSNat value) = withDict @(KnownNat n) value

-- | A natural number with its type index and dictionary.
data SomeNat where
  SomeNat :: (KnownNat n) => Proxy n -> SomeNat

-- | Give a runtime natural number its type index and dictionary.
someNatVal :: Natural -> SomeNat
someNatVal value =
  withSomeSNat
    value
    ( \(singleton :: SNat n) ->
        withKnownNat singleton (SomeNat (Proxy :: Proxy n))
    )

-- | Prove type equality when the natural numbers are equal.
sameNat :: forall a b proxy1 proxy2. (KnownNat a, KnownNat b) => proxy1 a -> proxy2 b -> Maybe (a :~: b)
sameNat left right =
  case natVal left == natVal right of
    True -> Just (unsafeCoerce (Refl :: a :~: a))
    False -> Nothing
