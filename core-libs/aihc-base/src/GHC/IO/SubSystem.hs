-- | This module re-exports "GHC.Internal.IO.SubSystem". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.SubSystem
  ( module GHC.Internal.IO.SubSystem,
  )
where

import GHC.Internal.IO.SubSystem
