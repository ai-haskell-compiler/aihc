-- | This module re-exports "GHC.Internal.Data.Void". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Void
  ( module GHC.Internal.Data.Void,
  )
where

import GHC.Internal.Data.Void
