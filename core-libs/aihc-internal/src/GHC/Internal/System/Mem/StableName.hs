-- | Stable names. This module re-exports 'GHC.StableName'.
module GHC.Internal.System.Mem.StableName
  ( StableName,
    eqStableName,
    hashStableName,
    makeStableName,
  )
where

import GHC.Internal.StableName (StableName (..), eqStableName, hashStableName, makeStableName)
