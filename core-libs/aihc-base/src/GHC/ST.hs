-- | This module re-exports "GHC.Internal.ST". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ST
  ( module GHC.Internal.ST,
  )
where

import GHC.Internal.ST
