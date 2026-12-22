-- | This module re-exports "GHC.Internal.Data.Bits". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Bits
  ( module GHC.Internal.Data.Bits,
  )
where

import GHC.Internal.Data.Bits
