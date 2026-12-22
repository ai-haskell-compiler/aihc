-- | This module re-exports "GHC.Internal.Data.Function". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Function
  ( module GHC.Internal.Data.Function,
  )
where

import GHC.Internal.Data.Function
