-- | This module re-exports "GHC.Internal.Data.String". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.String
  ( module GHC.Internal.Data.String,
  )
where

import GHC.Internal.Data.String
