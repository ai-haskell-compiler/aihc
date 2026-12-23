-- | This module re-exports "GHC.Internal.Natural". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Natural
  ( module GHC.Internal.Natural,
  )
where

import GHC.Internal.Natural
