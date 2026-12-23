-- | This module re-exports "GHC.Internal.Numeric". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Numeric
  ( module GHC.Internal.Numeric,
  )
where

import GHC.Internal.Numeric
