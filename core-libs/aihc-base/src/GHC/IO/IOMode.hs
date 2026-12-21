-- | This module re-exports "GHC.Internal.IO.IOMode". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.IOMode
  ( module GHC.Internal.IO.IOMode,
  )
where

import GHC.Internal.IO.IOMode
