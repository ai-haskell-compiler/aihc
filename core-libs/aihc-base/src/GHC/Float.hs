-- | This module re-exports "GHC.Internal.Float". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Float
  ( module GHC.Internal.Float,
  )
where

import GHC.Internal.Float
