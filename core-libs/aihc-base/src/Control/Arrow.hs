-- | This module re-exports "GHC.Internal.Control.Arrow". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Arrow
  ( module GHC.Internal.Control.Arrow,
  )
where

import GHC.Internal.Control.Arrow
