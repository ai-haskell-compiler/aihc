-- | This module re-exports "GHC.Internal.Control.Category". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Category
  ( module GHC.Internal.Control.Category,
  )
where

import GHC.Internal.Control.Category
