-- | This module re-exports "GHC.Internal.ArrayArray". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ArrayArray
  ( module GHC.Internal.ArrayArray,
  )
where

import GHC.Internal.ArrayArray
