-- | This module re-exports "GHC.Internal.System.IO.Error". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module System.IO.Error
  ( module GHC.Internal.System.IO.Error,
  )
where

import GHC.Internal.System.IO.Error
