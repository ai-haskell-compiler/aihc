-- | This module re-exports "GHC.Internal.Unsafe.Coerce". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Unsafe.Coerce
  ( module GHC.Internal.Unsafe.Coerce,
  )
where

import GHC.Internal.Unsafe.Coerce
