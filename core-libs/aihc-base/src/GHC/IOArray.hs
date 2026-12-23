-- | This module re-exports "GHC.Internal.IOArray". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IOArray
  ( module GHC.Internal.IOArray,
  )
where

import GHC.Internal.IOArray
