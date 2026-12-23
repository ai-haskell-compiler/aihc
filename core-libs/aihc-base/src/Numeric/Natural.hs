-- | This module re-exports "GHC.Internal.Numeric.Natural". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Numeric.Natural
  ( module GHC.Internal.Numeric.Natural,
  )
where

import GHC.Internal.Numeric.Natural
