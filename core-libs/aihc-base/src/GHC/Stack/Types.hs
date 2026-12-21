-- | This module re-exports "GHC.Internal.Stack.Types". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Stack.Types
  ( module GHC.Internal.Stack.Types,
  )
where

import GHC.Internal.Stack.Types
