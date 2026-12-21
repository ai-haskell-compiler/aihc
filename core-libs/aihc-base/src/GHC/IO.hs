-- | This module re-exports "GHC.Internal.IO". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO
  ( module GHC.Internal.IO,
  )
where

import GHC.Internal.IO
