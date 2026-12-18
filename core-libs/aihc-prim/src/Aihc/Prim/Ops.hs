{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Primitive operations that GHC.Prim of GHC does not export.
--
-- Some of these operations are only in aihc. GHC exports the others from a
-- different module, for example seq# from GHC.Exts. These modules re-export
-- them from here. GHC.Prim does not export them. Thus, a program that
-- imports them from GHC.Prim fails with aihc, as it fails with GHC.
module Aihc.Prim.Ops
  ( seq#,
    unsafeCoerce#,
    resizeSmallMutableArray#,
    aihcInfoSource#,
    newDelayTVar#,
    stmBegin#,
    stmCommit#,
    stmAbort#,
    stmActive#,
  )
where

import GHC.Prim (Addr#, Int#, RealWorld, SmallMutableArray#, State#, TVar#)
import GHC.Types (Levity (..), RuntimeRep (..), TYPE)

-- | Force the first argument, sequenced against the state token.
foreign import prim seq# :: forall a d. a -> State# d -> (# State# d, a #)

foreign import prim unsafeCoerce# :: forall (q :: RuntimeRep) (r :: RuntimeRep) (a :: TYPE q) (b :: TYPE r). a -> b

foreign import prim resizeSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> a -> State# d -> (# State# d, SmallMutableArray# d a #)

-- | The entry of the info table map for the info table of a value, after
-- its indirections, or the null address. The entry is in static memory, so
-- the address stays valid. The value is not evaluated.
foreign import prim aihcInfoSource# :: a -> State# RealWorld -> (# State# RealWorld, Addr# #)

foreign import prim newDelayTVar# :: Int# -> a -> a -> State# RealWorld -> (# State# RealWorld, TVar# RealWorld a #)

-- | Begin a transaction or a nested savepoint of the current thread. A
-- commit gives one when it applied the writes and zero when a read no
-- longer holds. An abort gives one when every read still holds.
foreign import prim stmBegin# :: State# RealWorld -> State# RealWorld

foreign import prim stmCommit# :: State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim stmAbort# :: State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim stmActive# :: State# RealWorld -> (# State# RealWorld, Int# #)
