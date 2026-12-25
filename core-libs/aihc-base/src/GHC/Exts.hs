-- | This module re-exports "GHC.Internal.Exts". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Exts
  ( module GHC.Internal.Exts,
  )
where

import GHC.Internal.Exts
