{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Unchecked coercions between types.
module GHC.Internal.Unsafe.Coerce
  ( unsafeCoerce,
    unsafeCoerceUnlifted,
    unsafeCoerce#,
    UnsafeEquality (..),
    unsafeEqualityProof,
  )
where

import GHC.Prim (unsafeCoerce#)
import GHC.Types (UnliftedType)

-- | Change the type of a value with no check.
-- The two types must have the same representation.
unsafeCoerce :: a -> b
unsafeCoerce = unsafeCoerce#

-- | Change the type of an unlifted value with no check.
-- The two types must have the same representation.
unsafeCoerceUnlifted :: forall (a :: UnliftedType) (b :: UnliftedType). a -> b
unsafeCoerceUnlifted = unsafeCoerce#

-- | A proof that two types are equal. Only 'unsafeEqualityProof' makes a
-- proof for two types that are not equal. A match on 'UnsafeRefl' makes
-- the two types equal in its branch.
data UnsafeEquality a b where
  UnsafeRefl :: UnsafeEquality a a

-- | A proof that two types are equal, with no check.
-- The two types must have the same representation.
unsafeEqualityProof :: forall a b. UnsafeEquality a b
unsafeEqualityProof = unsafeCoerce# (UnsafeRefl :: UnsafeEquality a a)
