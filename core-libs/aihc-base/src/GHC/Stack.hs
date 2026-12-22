-- | This module re-exports "GHC.Internal.Stack". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Stack
  ( module GHC.Internal.Stack,
  )
where

import GHC.Internal.Stack
