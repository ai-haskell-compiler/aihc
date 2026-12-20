-- | This module re-exports "GHC.Internal.TypeError". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.TypeError
  ( module GHC.Internal.TypeError,
  )
where

import GHC.Internal.TypeError
