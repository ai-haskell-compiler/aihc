{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}

-- | Pointer equality operations. GHC gives these names in a module with
-- this name, and 'GHC.Exts' exports them again.
module GHC.Prim.PtrEq
  ( reallyUnsafePtrEquality,
    unsafePtrEquality#,
    sameArray#,
    sameSmallArray#,
    sameByteArray#,
    eqStableName#,
  )
where

import GHC.Prim (Array#, ByteArray#, Int#, SmallArray#, StableName#, reallyUnsafePtrEquality#)
import GHC.Types (Levity, RuntimeRep (BoxedRep), TYPE, UnliftedType)

foreign import prim eqStableName# :: forall {l :: Levity} {k :: Levity} (a :: TYPE ('BoxedRep l)) (b :: TYPE ('BoxedRep k)). StableName# a -> StableName# b -> Int#

-- | Compare the pointers of two lifted values of the same type.
reallyUnsafePtrEquality :: a -> a -> Int#
reallyUnsafePtrEquality = reallyUnsafePtrEquality#

-- | Compare the pointers of two unlifted values.
unsafePtrEquality# :: forall (a :: UnliftedType) (b :: UnliftedType). a -> b -> Int#
unsafePtrEquality# = reallyUnsafePtrEquality#

-- | Return 1# when the two arrays are the same object.
sameArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Array# a -> Array# a -> Int#
sameArray# = unsafePtrEquality#

-- | Return 1# when the two small arrays are the same object.
sameSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). SmallArray# a -> SmallArray# a -> Int#
sameSmallArray# = unsafePtrEquality#

-- | Return 1# when the two byte arrays are the same object.
sameByteArray# :: ByteArray# -> ByteArray# -> Int#
sameByteArray# = unsafePtrEquality#
