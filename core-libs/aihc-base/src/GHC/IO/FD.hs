-- | This module re-exports "GHC.Internal.IO.FD". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.FD
  ( module GHC.Internal.IO.FD,
  )
where

import GHC.Internal.IO.FD
