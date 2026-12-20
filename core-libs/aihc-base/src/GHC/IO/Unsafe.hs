-- | This module re-exports "GHC.Internal.IO.Unsafe". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Unsafe
  ( module GHC.Internal.IO.Unsafe,
  )
where

import GHC.Internal.IO.Unsafe
