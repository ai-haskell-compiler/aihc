-- | This module re-exports "GHC.Internal.Int". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Int
  ( module GHC.Internal.Int,
  )
where

import GHC.Internal.Int
