-- | This module re-exports "GHC.Internal.Foreign.ForeignPtr". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.ForeignPtr
  ( module GHC.Internal.Foreign.ForeignPtr,
  )
where

import GHC.Internal.Foreign.ForeignPtr
