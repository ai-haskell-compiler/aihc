-- | This module re-exports "GHC.Internal.Debug.Trace". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Debug.Trace
  ( module GHC.Internal.Debug.Trace,
  )
where

import GHC.Internal.Debug.Trace
