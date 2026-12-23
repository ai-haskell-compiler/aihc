-- | This module re-exports "GHC.Internal.Bignum.Natural". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Num.Natural
  ( module GHC.Internal.Bignum.Natural,
  )
where

import GHC.Internal.Bignum.Natural
