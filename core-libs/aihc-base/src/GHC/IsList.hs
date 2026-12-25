-- | This module re-exports "GHC.Internal.IsList". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IsList
  ( module GHC.Internal.IsList,
  )
where

import GHC.Internal.IsList
