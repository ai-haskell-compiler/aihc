-- | This module re-exports "GHC.Internal.ExecutionStack.Internal". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ExecutionStack.Internal
  ( module GHC.Internal.ExecutionStack.Internal,
  )
where

import GHC.Internal.ExecutionStack.Internal
