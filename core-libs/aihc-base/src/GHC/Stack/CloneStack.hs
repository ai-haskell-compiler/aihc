-- | This module re-exports "GHC.Internal.Stack.CloneStack". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Stack.CloneStack
  ( module GHC.Internal.Stack.CloneStack,
  )
where

import GHC.Internal.Stack.CloneStack
