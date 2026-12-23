-- | This module re-exports "GHC.Internal.IO.Handle.FD". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Handle.FD
  ( module GHC.Internal.IO.Handle.FD,
  )
where

import GHC.Internal.IO.Handle.FD
