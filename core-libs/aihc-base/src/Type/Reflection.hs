-- | This module re-exports "GHC.Internal.Type.Reflection". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Type.Reflection
  ( module GHC.Internal.Type.Reflection,
  )
where

import GHC.Internal.Type.Reflection
