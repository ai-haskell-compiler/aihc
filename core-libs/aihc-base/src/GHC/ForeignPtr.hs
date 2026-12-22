-- | This module re-exports "GHC.Internal.ForeignPtr". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ForeignPtr
  ( module GHC.Internal.ForeignPtr,
  )
where

import GHC.Internal.ForeignPtr
