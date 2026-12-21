-- | This module re-exports "GHC.Internal.MVar". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.MVar
  ( module GHC.Internal.MVar,
  )
where

import GHC.Internal.MVar
