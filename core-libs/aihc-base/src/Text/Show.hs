-- | This module re-exports "GHC.Internal.Text.Show". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Text.Show
  ( module GHC.Internal.Text.Show,
  )
where

import GHC.Internal.Text.Show
