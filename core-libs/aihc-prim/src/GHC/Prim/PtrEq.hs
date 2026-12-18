{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}

module GHC.Prim.PtrEq
  ( eqStableName#,
    sameMVar#,
    sameMutVar#,
    sameMutableArray#,
    sameMutableByteArray#,
    sameSmallMutableArray#,
    sameTVar#,
  )
where

import GHC.Prim (Int#, MVar#, MutVar#, MutableArray#, MutableByteArray#, SmallMutableArray#, StableName#, TVar#)
import GHC.Types (Levity (..), RuntimeRep (..), TYPE)

foreign import prim eqStableName# :: StableName# a -> StableName# b -> Int#

foreign import prim sameMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> MVar# d a -> Int#

foreign import prim sameMutVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MutVar# d a -> MutVar# d a -> Int#

foreign import prim sameMutableArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> MutableArray# d a -> Int#

foreign import prim sameMutableByteArray# :: MutableByteArray# d -> MutableByteArray# d -> Int#

foreign import prim sameSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> SmallMutableArray# d a -> Int#

foreign import prim sameTVar# :: TVar# d a -> TVar# d a -> Int#
