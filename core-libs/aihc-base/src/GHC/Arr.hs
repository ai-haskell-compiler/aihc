-- | This module re-exports "GHC.Internal.Arr". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Arr
  ( module GHC.Internal.Arr,
  )
where

import GHC.Internal.Arr
