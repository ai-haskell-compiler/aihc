-- | This module re-exports "GHC.Internal.Storable". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Storable
  ( module GHC.Internal.Storable,
  )
where

import GHC.Internal.Storable
