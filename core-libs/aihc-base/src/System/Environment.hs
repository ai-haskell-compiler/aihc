-- | This module re-exports "GHC.Internal.System.Environment". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module System.Environment
  ( module GHC.Internal.System.Environment,
  )
where

import GHC.Internal.System.Environment
