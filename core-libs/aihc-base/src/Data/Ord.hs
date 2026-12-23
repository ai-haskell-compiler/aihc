-- | This module re-exports "GHC.Internal.Data.Ord". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Ord
  ( module GHC.Internal.Data.Ord,
  )
where

import GHC.Internal.Data.Ord
