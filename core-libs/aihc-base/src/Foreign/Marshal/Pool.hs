-- | This module re-exports "GHC.Internal.Foreign.Marshal.Pool". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Marshal.Pool
  ( module GHC.Internal.Foreign.Marshal.Pool,
  )
where

import GHC.Internal.Foreign.Marshal.Pool
