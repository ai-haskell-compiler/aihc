-- | This module re-exports "GHC.Internal.Data.Foldable". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Foldable
  ( module GHC.Internal.Data.Foldable,
  )
where

import GHC.Internal.Data.Foldable
