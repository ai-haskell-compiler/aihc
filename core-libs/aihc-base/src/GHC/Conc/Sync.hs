-- | This module re-exports "GHC.Internal.Conc.Sync". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Conc.Sync
  ( module GHC.Internal.Conc.Sync,
  )
where

import GHC.Internal.Conc.Sync
