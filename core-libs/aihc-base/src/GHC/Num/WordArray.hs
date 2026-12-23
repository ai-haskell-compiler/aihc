-- | This module re-exports "GHC.Internal.Bignum.WordArray". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Num.WordArray
  ( module GHC.Internal.Bignum.WordArray,
  )
where

import GHC.Internal.Bignum.WordArray
