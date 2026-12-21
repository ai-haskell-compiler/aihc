-- | This module re-exports "GHC.Internal.Stable". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Stable
  ( module GHC.Internal.Stable,
  )
where

import GHC.Internal.Stable
