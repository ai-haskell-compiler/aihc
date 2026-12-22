-- | This module re-exports "GHC.Internal.Foreign.Marshal.Error". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Marshal.Error
  ( module GHC.Internal.Foreign.Marshal.Error,
  )
where

import GHC.Internal.Foreign.Marshal.Error
