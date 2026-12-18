{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}

module GHC.Prim.PtrEq (eqStableName#) where

import GHC.Prim (Int#, StableName#)
import GHC.Types (Levity, RuntimeRep (BoxedRep), TYPE)

foreign import prim eqStableName# :: forall {l :: Levity} {k :: Levity} (a :: TYPE ('BoxedRep l)) (b :: TYPE ('BoxedRep k)). StableName# a -> StableName# b -> Int#
