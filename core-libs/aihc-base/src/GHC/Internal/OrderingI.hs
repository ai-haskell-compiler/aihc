{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | The construction of an 'OrderingI' from an ordering of values.
-- "GHC.TypeNats" and "GHC.TypeLits" use it for their comparison functions.
module GHC.Internal.OrderingI
  ( unsafeOrderingI,
  )
where

import Data.Type.Equality ((:~:) (..))
import GHC.Internal.Data.Type.Ord (Compare, OrderingI (..))
import GHC.Types (Ordering (..))
import GHC.Internal.Unsafe.Coerce (unsafeCoerce)

-- | The proof of the ordering of two types, from the ordering of their
-- values. The caller must make sure that the two orderings are the same.
unsafeOrderingI :: forall a b. Ordering -> OrderingI a b
unsafeOrderingI ordering =
  case ordering of
    LT -> case unsafeCoerce (Refl :: 'LT :~: 'LT) :: Compare a b :~: 'LT of
      Refl -> LTI
    EQ -> case unsafeCoerce (Refl :: a :~: a) :: a :~: b of
      Refl -> EQI
    GT -> case unsafeCoerce (Refl :: 'GT :~: 'GT) :: Compare a b :~: 'GT of
      Refl -> GTI
