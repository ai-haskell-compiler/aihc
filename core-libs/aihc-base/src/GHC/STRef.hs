-- | This module re-exports "GHC.Internal.STRef". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.STRef
  ( module GHC.Internal.STRef,
  )
where

import GHC.Internal.STRef
