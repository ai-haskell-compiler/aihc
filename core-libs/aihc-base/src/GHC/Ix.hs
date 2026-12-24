-- | This module re-exports "GHC.Internal.Ix". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Ix
  ( module GHC.Internal.Ix,
  )
where

import GHC.Internal.Ix
