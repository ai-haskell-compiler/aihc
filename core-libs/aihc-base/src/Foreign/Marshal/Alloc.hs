-- | This module re-exports "GHC.Internal.Foreign.Marshal.Alloc". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Marshal.Alloc
  ( module GHC.Internal.Foreign.Marshal.Alloc,
  )
where

import GHC.Internal.Foreign.Marshal.Alloc
