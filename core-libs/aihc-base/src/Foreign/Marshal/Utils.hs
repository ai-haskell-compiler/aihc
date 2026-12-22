-- | This module re-exports "GHC.Internal.Foreign.Marshal.Utils". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Marshal.Utils
  ( module GHC.Internal.Foreign.Marshal.Utils,
  )
where

import GHC.Internal.Foreign.Marshal.Utils
