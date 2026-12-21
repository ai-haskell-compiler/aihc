-- | This module re-exports "GHC.Internal.Ptr". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Ptr
  ( module GHC.Internal.Ptr,
  )
where

import GHC.Internal.Ptr
