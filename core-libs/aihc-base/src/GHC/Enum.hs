-- | This module re-exports "GHC.Internal.Enum". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Enum
  ( module GHC.Internal.Enum,
  )
where

import GHC.Internal.Enum
