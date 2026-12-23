-- | This module re-exports "GHC.Internal.Bignum.Primitives". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Num.Primitives
  ( module GHC.Internal.Bignum.Primitives,
  )
where

import GHC.Internal.Bignum.Primitives
