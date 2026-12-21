-- | This module re-exports "GHC.Internal.Show". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Show
  ( module GHC.Internal.Show,
  )
where

import GHC.Internal.Show
