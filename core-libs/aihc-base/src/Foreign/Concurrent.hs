-- | This module re-exports "GHC.Internal.Foreign.Concurrent". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.Concurrent
  ( module GHC.Internal.Foreign.Concurrent,
  )
where

import GHC.Internal.Foreign.Concurrent
