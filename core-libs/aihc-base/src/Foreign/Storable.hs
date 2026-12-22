-- | This module re-exports "GHC.Internal.Foreign.Storable". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Storable
  ( module GHC.Internal.Foreign.Storable,
  )
where

import GHC.Internal.Foreign.Storable
