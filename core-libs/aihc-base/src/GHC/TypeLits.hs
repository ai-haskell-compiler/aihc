-- | This module re-exports "GHC.Internal.TypeLits". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.TypeLits
  ( module GHC.Internal.TypeLits,
  )
where

import GHC.Internal.TypeLits
