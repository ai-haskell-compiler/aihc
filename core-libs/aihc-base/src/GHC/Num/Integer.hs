-- | This module re-exports "GHC.Internal.Bignum.Integer". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Num.Integer
  ( module GHC.Internal.Bignum.Integer,
  )
where

import GHC.Internal.Bignum.Integer
