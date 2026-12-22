-- | This module re-exports "GHC.Internal.IO.Handle.Internals". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Handle.Internals
  ( module GHC.Internal.IO.Handle.Internals,
  )
where

import GHC.Internal.IO.Handle.Internals
