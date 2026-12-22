-- | This module re-exports "GHC.Internal.Clock". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Clock
  ( module GHC.Internal.Clock,
  )
where

import GHC.Internal.Clock
