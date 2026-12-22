-- | This module re-exports "GHC.Internal.IORef". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IORef
  ( module GHC.Internal.IORef,
  )
where

import GHC.Internal.IORef
