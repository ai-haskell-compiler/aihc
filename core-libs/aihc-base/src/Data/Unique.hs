-- | This module re-exports "GHC.Internal.Data.Unique". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Unique
  ( module GHC.Internal.Data.Unique,
  )
where

import GHC.Internal.Data.Unique
