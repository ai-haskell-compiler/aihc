-- | This module re-exports "GHC.Internal.Stack.CCS". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Stack.CCS
  ( module GHC.Internal.Stack.CCS,
  )
where

import GHC.Internal.Stack.CCS
