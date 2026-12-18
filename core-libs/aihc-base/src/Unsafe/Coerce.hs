{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}

-- | Unchecked coercions between types.
module Unsafe.Coerce (unsafeCoerce, unsafeCoerceUnlifted, unsafeCoerce#) where

import GHC.Prim ()
import Aihc.Prim.Ops (unsafeCoerce#)
import GHC.Types (UnliftedType)

-- | Change the type of a value with no check.
-- The two types must have the same representation.
unsafeCoerce :: a -> b
unsafeCoerce = unsafeCoerce#

-- | Change the type of an unlifted value with no check.
-- The two types must have the same representation.
unsafeCoerceUnlifted :: forall (a :: UnliftedType) (b :: UnliftedType). a -> b
unsafeCoerceUnlifted = unsafeCoerce#
