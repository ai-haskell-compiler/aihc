-- | This module re-exports "GHC.Internal.Foreign.Ptr". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Ptr
  ( module GHC.Internal.Foreign.Ptr,
  )
where

import GHC.Internal.Foreign.Ptr
