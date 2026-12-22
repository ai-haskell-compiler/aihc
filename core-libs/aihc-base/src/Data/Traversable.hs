-- | This module re-exports "GHC.Internal.Data.Traversable". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Traversable
  ( module GHC.Internal.Data.Traversable,
  )
where

import GHC.Internal.Data.Traversable
