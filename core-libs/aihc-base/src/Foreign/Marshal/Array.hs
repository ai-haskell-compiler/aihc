-- | This module re-exports "GHC.Internal.Foreign.Marshal.Array". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Marshal.Array
  ( module GHC.Internal.Foreign.Marshal.Array,
  )
where

import GHC.Internal.Foreign.Marshal.Array
