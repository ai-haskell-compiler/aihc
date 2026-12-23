-- | This module re-exports "GHC.Internal.Bignum.BigNat". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Num.BigNat
  ( module GHC.Internal.Bignum.BigNat,
  )
where

import GHC.Internal.Bignum.BigNat
