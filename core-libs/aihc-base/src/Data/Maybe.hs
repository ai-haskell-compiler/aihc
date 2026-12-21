-- | This module re-exports "GHC.Internal.Data.Maybe". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Maybe
  ( module GHC.Internal.Data.Maybe,
  )
where

import GHC.Internal.Data.Maybe
