-- | This module re-exports "GHC.Internal.Data.Monoid". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Monoid
  ( module GHC.Internal.Data.Monoid,
  )
where

import GHC.Internal.Data.Monoid
