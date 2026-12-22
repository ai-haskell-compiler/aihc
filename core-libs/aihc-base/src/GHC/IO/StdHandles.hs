-- | This module re-exports "GHC.Internal.IO.StdHandles". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.StdHandles
  ( module GHC.Internal.IO.StdHandles,
  )
where

import GHC.Internal.IO.StdHandles
