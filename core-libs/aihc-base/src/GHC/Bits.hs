-- | This module re-exports "GHC.Internal.Bits". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Bits
  ( module GHC.Internal.Bits,
  )
where

import GHC.Internal.Bits
