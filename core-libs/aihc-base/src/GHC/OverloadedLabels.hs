-- | This module re-exports "GHC.Internal.OverloadedLabels". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.OverloadedLabels
  ( module GHC.Internal.OverloadedLabels,
  )
where

import GHC.Internal.OverloadedLabels
