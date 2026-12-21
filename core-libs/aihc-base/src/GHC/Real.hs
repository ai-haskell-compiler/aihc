-- | This module re-exports "GHC.Internal.Real". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Real
  ( module GHC.Internal.Real,
  )
where

import GHC.Internal.Real
