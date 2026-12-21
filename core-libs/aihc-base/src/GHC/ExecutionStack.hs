-- | This module re-exports "GHC.Internal.ExecutionStack". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ExecutionStack
  ( module GHC.Internal.ExecutionStack,
  )
where

import GHC.Internal.ExecutionStack
