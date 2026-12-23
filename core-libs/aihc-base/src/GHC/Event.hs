-- | This module re-exports "GHC.Internal.Event". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Event
  ( module GHC.Internal.Event,
  )
where

import GHC.Internal.Event
