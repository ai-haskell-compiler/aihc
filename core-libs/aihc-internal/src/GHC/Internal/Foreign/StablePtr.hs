-- | Stable pointers.
module GHC.Internal.Foreign.StablePtr
  ( StablePtr,
    newStablePtr,
    deRefStablePtr,
    freeStablePtr,
    castStablePtrToPtr,
    castPtrToStablePtr,
  )
where

import GHC.Internal.Stable (StablePtr, castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
