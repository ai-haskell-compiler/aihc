-- | This module re-exports "GHC.Internal.Data.Version". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Version
  ( module GHC.Internal.Data.Version,
  )
where

import GHC.Internal.Data.Version
