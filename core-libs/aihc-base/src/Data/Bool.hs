-- | This module re-exports "GHC.Internal.Data.Bool". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Bool
  ( module GHC.Internal.Data.Bool,
  )
where

import GHC.Internal.Data.Bool
