-- | This module re-exports "GHC.Internal.Weak". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Weak
  ( module GHC.Internal.Weak,
  )
where

import GHC.Internal.Weak
