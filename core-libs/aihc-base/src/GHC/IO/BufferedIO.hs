-- | This module re-exports "GHC.Internal.IO.BufferedIO". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.BufferedIO
  ( module GHC.Internal.IO.BufferedIO,
  )
where

import GHC.Internal.IO.BufferedIO
