-- | This module re-exports "GHC.Internal.Conc.IO". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Conc.IO
  ( module GHC.Internal.Conc.IO,
  )
where

import GHC.Internal.Conc.IO
