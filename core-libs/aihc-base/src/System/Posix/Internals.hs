-- | This module re-exports "GHC.Internal.System.Posix.Internals". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module System.Posix.Internals
  ( module GHC.Internal.System.Posix.Internals,
  )
where

import GHC.Internal.System.Posix.Internals
