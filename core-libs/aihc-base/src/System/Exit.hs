-- | This module re-exports "GHC.Internal.System.Exit". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module System.Exit
  ( module GHC.Internal.System.Exit,
  )
where

import GHC.Internal.System.Exit
