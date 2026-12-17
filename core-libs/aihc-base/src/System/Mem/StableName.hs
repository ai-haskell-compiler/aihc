-- | Stable names. This module re-exports 'GHC.StableName'.
module System.Mem.StableName
  ( StableName (..),
    eqStableName,
    hashStableName,
    makeStableName,
  )
where

import GHC.StableName (StableName (..), eqStableName, hashStableName, makeStableName)
