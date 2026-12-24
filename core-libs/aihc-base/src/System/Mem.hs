-- | This module re-exports "GHC.Internal.System.Mem". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module System.Mem
  ( module GHC.Internal.System.Mem,
  )
where

import GHC.Internal.System.Mem
