-- | This module re-exports "GHC.Internal.Foreign.Marshal.Unsafe". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Marshal.Unsafe
  ( module GHC.Internal.Foreign.Marshal.Unsafe,
  )
where

import GHC.Internal.Foreign.Marshal.Unsafe
